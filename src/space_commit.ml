open Cid
open Lt_hash
open Dag_cbor
open Syntax

(** Space repo commits ({e experimental}), as merged in
    {{:https://github.com/bluesky-social/atproto/pull/6031}bluesky-social/atproto#6031}
    ([com.atproto.space.defs#commit]).

    A space repo has no MST and its commits are {b not signed}. A commit
    is [{ver; repo; space; rev; data}] where [data] is the SHA-256 digest
    of an {!Lt_hash} set hash over the repo's records: each record
    contributes the element [{collection}/{rkey}/{cid}]. The repo host
    authenticates a commit to each syncer with a per-request MAC
    ({!Space_mac}), so a leaked commit carries no proof of authorship.

    This module builds and checks commits. It does not start or stub a
    repo host or space host. *)
module Space_commit : sig
  val version : int
  (** Commit format version ([1]). *)

  val max_record_size : int
  (** Largest DRISL encoding of a space record (1 MiB). *)

  type t = {
    ver : int;
    repo : string;  (** Author DID. *)
    space : string;  (** Space ref ([at:space/...]). *)
    rev : string;  (** TID. *)
    data : string;  (** 32-byte SHA-256 of the repo's LtHash state. *)
  }

  type op = {
    collection : string;
    rkey : string;
    cid : Cid.t option;  (** Record after the op; [None] for a delete. *)
    prev : Cid.t option;  (** Record before the op; [None] for a create. *)
  }

  exception Invalid of string

  val element : collection:string -> rkey:string -> Cid.t -> string
  (** Set-hash element [{collection}/{rkey}/{cid}]. *)

  val add : Lt_hash.t -> collection:string -> rkey:string -> Cid.t -> Lt_hash.t

  val remove :
    Lt_hash.t -> collection:string -> rkey:string -> Cid.t -> Lt_hash.t

  val apply_op : Lt_hash.t -> op -> Lt_hash.t
  (** Remove [prev] (if any) then add [cid] (if any). *)

  val apply_ops : Lt_hash.t -> op list -> Lt_hash.t

  val of_records : (string * string * Cid.t) list -> Lt_hash.t
  (** Set hash over [(collection, rkey, cid)] records. *)

  val make : space:string -> repo:string -> rev:string -> Lt_hash.t -> t
  (** Commit over the current set hash. Validates [space] (space ref),
      [repo] (DID), and [rev] (TID). *)

  val matches : Lt_hash.t -> t -> bool
  (** Whether a set hash matches a commit's [data]. Authenticate the
      commit first ({!Space_mac.Space_mac.verify_commit}); on its own this says
      nothing about authenticity. *)

  val check : space:string -> repo:string -> t -> unit
  (** Raise [Invalid] unless the commit has version [1] and is for the
      requested [space] and [repo]. *)

  val to_json : t -> Yojson.Safe.t
  (** Lexicon JSON ([data] as [{"$bytes": ...}]). *)

  val of_json : Yojson.Safe.t -> t
  (** Parse [com.atproto.space.defs#commit]. Raises [Invalid]. *)

  val to_cbor : ?type_:string -> t -> Dag_cbor.value
  (** DRISL map; with [type_] adds a [$type] (e.g. the
      [atproto-space-repo] STAR profile). *)

  val of_cbor : Dag_cbor.value -> t
  (** Parse a DRISL commit map (extra keys such as [$type] ignored). *)
end = struct
  let version = 1
  let max_record_size = 1024 * 1024

  type t = {
    ver : int;
    repo : string;
    space : string;
    rev : string;
    data : string;
  }

  type op = {
    collection : string;
    rkey : string;
    cid : Cid.t option;
    prev : Cid.t option;
  }

  exception Invalid of string

  let fail msg = raise (Invalid msg)

  let element ~collection ~rkey cid =
    Lt_hash.element ~collection ~rkey ~record_cid:(Cid.to_string cid)

  let add h ~collection ~rkey cid =
    Lt_hash.add h (element ~collection ~rkey cid)

  let remove h ~collection ~rkey cid =
    Lt_hash.remove h (element ~collection ~rkey cid)

  let apply_op h (op : op) =
    let h =
      match op.prev with
      | Some prev -> remove h ~collection:op.collection ~rkey:op.rkey prev
      | None -> h
    in
    match op.cid with
    | Some cid -> add h ~collection:op.collection ~rkey:op.rkey cid
    | None -> h

  let apply_ops h ops = List.fold_left apply_op h ops

  let of_records records =
    List.fold_left
      (fun h (collection, rkey, cid) -> add h ~collection ~rkey cid)
      (Lt_hash.empty ()) records

  let validate_fields ~space ~repo ~rev =
    if not (At_uri.Space.is_space_ref space) then
      fail ("commit space must be a space ref: " ^ space);
    if not (Syntax.is_valid_did repo) then
      fail ("commit repo must be a DID: " ^ repo);
    if not (Tid.Tid.is_valid rev) then fail ("commit rev must be a TID: " ^ rev)

  let make ~space ~repo ~rev h =
    validate_fields ~space ~repo ~rev;
    { ver = version; repo; space; rev; data = Lt_hash.hash h }

  let matches h c = String.equal (Lt_hash.hash h) c.data

  let check ~space ~repo c =
    if c.ver <> version then
      fail (Printf.sprintf "unsupported commit version: %d" c.ver);
    if c.repo <> repo then fail ("commit is for another repo: " ^ c.repo);
    if c.space <> space then fail ("commit is for another space: " ^ c.space)

  let bytes_json raw =
    `Assoc
      [ ("$bytes", `String (Base64url.Base64url.encode_std ~pad:false raw)) ]

  let to_json c =
    `Assoc
      [
        ("ver", `Int c.ver);
        ("repo", `String c.repo);
        ("space", `String c.space);
        ("rev", `String c.rev);
        ("data", bytes_json c.data);
      ]

  let finish ~ver ~repo ~space ~rev ~data =
    validate_fields ~space ~repo ~rev;
    if String.length data <> 32 then fail "commit data must be 32 bytes";
    { ver; repo; space; rev; data }

  let of_json json =
    let open Yojson.Safe.Util in
    try
      let str k = to_string (member k json) in
      let data =
        match member "data" json with
        | `Assoc [ ("$bytes", `String b64) ] ->
            Base64url.Base64url.decode_std b64
        | _ -> fail "commit data must be {\"$bytes\": ...}"
      in
      finish
        ~ver:(to_int (member "ver" json))
        ~repo:(str "repo") ~space:(str "space") ~rev:(str "rev") ~data
    with Type_error (msg, _) | Failure msg -> fail ("invalid commit: " ^ msg)

  let to_cbor ?type_ c =
    Dag_cbor.Map
      ((match type_ with
       | Some t -> [ ("$type", Dag_cbor.Text t) ]
       | None -> [])
      @ [
          ("ver", Dag_cbor.Int c.ver);
          ("repo", Dag_cbor.Text c.repo);
          ("space", Dag_cbor.Text c.space);
          ("rev", Dag_cbor.Text c.rev);
          ("data", Dag_cbor.Bytes c.data);
        ])

  let of_cbor v =
    try
      let fields = Dag_cbor.get_map v in
      let req k = Dag_cbor.require k fields in
      finish
        ~ver:(Dag_cbor.as_int (req "ver"))
        ~repo:(Dag_cbor.as_text (req "repo"))
        ~space:(Dag_cbor.as_text (req "space"))
        ~rev:(Dag_cbor.as_text (req "rev"))
        ~data:(Dag_cbor.as_bytes (req "data"))
    with Dag_cbor.Decode_error msg | Failure msg ->
      fail ("invalid commit: " ^ msg)
end
