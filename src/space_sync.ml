open Cid
open Dag_cbor
open Lt_hash
open Syntax
open Star
open Space_commit
open Space_mac

(** Space repo sync ({e experimental}), as merged in
    {{:https://github.com/bluesky-social/atproto/pull/6031}bluesky-social/atproto#6031}.

    - {b Repo archives}: [com.atproto.space.getRepo] returns a STAR file
      ({!Star}) with the [atproto-space-repo] profile: the commit (plus
      [$type]) as metadata, then one [{collection}/{rkey}] →
      DRISL-record pair per record, in strict byte order. Reading folds
      every record into a set hash and checks it against the commit.
    - {b Incremental sync}: [com.atproto.space.listRepoOps] entries are
      applied to a known [head] ([rev] + 2048-byte LtHash [state]) with
      {!Space_sync.apply_ops}, which checks every op against the known record CIDs
      and the result against the repo's commit.
    - {b Space meta archives}: [exportSpaceMeta] / [importSpaceMeta]
      STAR files with the [atproto-space-meta] profile (policy, policy
      state, writer set) for account migration.

    Pure functions over bytes and JSON; network calls live in
    {!Space_xrpc}. *)
module Space_sync : sig
  exception Verification_error of string
  (** A repo, record, or archive failed verification
      ([InvalidSpaceRepo] / [InvalidSpaceMeta] upstream). *)

  exception Repo_gap of string
  (** An operation log cannot be applied to a known state; fall back to
      a full [getRepo]. *)

  val repo_star_type : string
  (** [atproto-space-repo]. *)

  val repo_star_limits : Star.limits

  type record = {
    collection : string;
    rkey : string;
    cid : Cid.t;
    value : Dag_cbor.value;
  }

  val record_path : collection:string -> rkey:string -> string

  val parse_record_path : string -> string * string
  (** [{collection}/{rkey}]. Raises [Verification_error]. *)

  val serialize_record : Dag_cbor.value -> string * Cid.t
  (** DRISL bytes and CID of a record map. *)

  val write_repo : Space_commit.t -> (string * string * string) list -> string
  (** STAR archive from [(collection, rkey, record_bytes)] in strict path
      order, each record a canonical DRISL map (an importing host rejects
      others). Raises [Verification_error] otherwise. *)

  val read_repo : string -> Space_commit.t * record list
  (** Parse and check an archive without authenticating its commit (an
      account importing its own repo): canonical metadata, version 1,
      strict key order, map-valued records, and set hash = commit
      [data]. *)

  val verify_repo :
    space:string ->
    repo:string ->
    Space_mac.encapsulation ->
    Space_mac.headers ->
    string ->
    Space_commit.t * record list
  (** {!read_repo}, with the commit checked against the response's MAC
      ({!Space_mac.Space_mac.Mac_error}) before any record is read. *)

  (** {1 Incremental sync} *)

  type head = { rev : string; state : string }
  (** Last synced revision and LtHash state. *)

  type op_entry = {
    op_rev : string;
    op_collection : string;
    op_rkey : string;
    op_cid : Cid.t option;
    op_prev : Cid.t option;
    op_value : Yojson.Safe.t option;
  }

  val parse_op_entry : Yojson.Safe.t -> op_entry
  (** Raises [Verification_error] unless [rev] is a TID, [collection] an
      NSID, [rkey] a record key, and [cid] / [prev] CIDs or null. *)

  type change = {
    collection : string;
    rkey : string;
    cid : Cid.t option;  (** [None]: deleted. *)
    prev : Cid.t option;  (** Before the first op since [head]. *)
    record : Yojson.Safe.t option;
        (** Value from the log; [None] for deletes, or when the log omitted
            it (fetch with [getRecord] and compare [cid]). *)
  }

  type changes = { commit : Space_commit.t; head : head; changes : change list }

  val head_of_records : rev:string -> record list -> head

  val apply_ops :
    head:head ->
    lookup:(string -> string -> Cid.t option) ->
    commit:Space_commit.t ->
    op_entry list ->
    changes
  (** Apply every op after [head] (all pages of [listRepoOps], in
      order). [lookup collection rkey] gives the locally known CID.
      Raises [Repo_gap] on out-of-order or divergent ops or a final
      mismatch with [commit]; [Verification_error] if a listed value
      does not encode to its CID. Records created then deleted since
      [head] are dropped. *)

  (** {1 Space meta archives} *)

  val space_meta_star_type : string
  val space_meta_version : int

  type writer = {
    did : string;
    repo_rev : string;
    data : string;
    space_rev : string;
  }

  type meta_archive = {
    space : string;
    policy : Dag_cbor.value;
    policy_state : (string * Dag_cbor.value) list;
    writers : writer list;
  }

  val write_space_meta : meta_archive -> string

  val read_space_meta : string -> meta_archive
  (** Raises [Verification_error] on a missing policy, a section out of
      place, or a duplicate / out-of-order key. *)
end = struct
  exception Verification_error of string
  exception Repo_gap of string

  let fail msg = raise (Verification_error msg)
  let gap msg = raise (Repo_gap msg)
  let repo_star_type = "atproto-space-repo"

  let repo_star_limits =
    {
      Star.max_meta_length = Some (64 * 1024);
      max_key_length = Some (4 * 1024);
      max_value_length = Some Space_commit.max_record_size;
    }

  type record = {
    collection : string;
    rkey : string;
    cid : Cid.t;
    value : Dag_cbor.value;
  }

  let record_path ~collection ~rkey = collection ^ "/" ^ rkey

  let parse_record_path path =
    match String.split_on_char '/' path with
    | [ collection; rkey ] ->
        if not (Syntax.is_valid_nsid collection) then
          fail ("invalid NSID in record path: " ^ path);
        if not (Syntax.is_valid_record_key rkey) then
          fail ("invalid record key in record path: " ^ path);
        (collection, rkey)
    | _ -> fail ("invalid record path: " ^ path)

  let serialize_record value =
    let bytes = Dag_cbor.encode value in
    (bytes, Cid.create bytes)

  let check_order prev key path =
    match prev with
    | Some p when String.compare key p <= 0 ->
        fail ("records out of order at " ^ path)
    | _ -> ()

  let decode_record key bytes =
    let v =
      try Dag_cbor.decode bytes
      with Dag_cbor.Decode_error _ | Failure _ | Invalid_argument _ ->
        fail ("invalid record cbor at " ^ key)
    in
    match v with Dag_cbor.Map _ -> v | _ -> fail ("invalid record at " ^ key)

  let write_repo commit records =
    let _, pairs =
      List.fold_left
        (fun (prev, acc) (collection, rkey, bytes) ->
          let key = record_path ~collection ~rkey in
          ignore (parse_record_path key);
          check_order prev key key;
          (* An importing host re-encodes each record and rejects one
             whose bytes (hence CID) would change. *)
          if Dag_cbor.encode (decode_record key bytes) <> bytes then
            fail ("record is not canonical DRISL at " ^ key);
          (Some key, { Star.key; value = bytes } :: acc))
        (None, []) records
    in
    Star.write
      ~meta:(Space_commit.to_cbor ~type_:repo_star_type commit)
      (List.rev pairs)

  let star_read ?limits ?on_meta s ~init ~f =
    try Star.fold ?limits ?on_meta s ~init ~f
    with Star.Parse_error msg -> fail ("invalid STAR archive: " ^ msg)

  let commit_of_meta meta =
    (match meta with
    | Dag_cbor.Map fields
      when List.assoc_opt "$type" fields = Some (Dag_cbor.Text repo_star_type)
      ->
        ()
    | _ -> fail ("invalid repo metadata: $type must be " ^ repo_star_type));
    let commit =
      try Space_commit.of_cbor meta
      with Space_commit.Invalid msg -> fail ("invalid repo metadata: " ^ msg)
    in
    if commit.ver <> Space_commit.version then
      fail (Printf.sprintf "unsupported commit version: %d" commit.ver);
    commit

  (* [on_commit] runs on the archive's commit before any record is read
     (upstream verifies the MAC first). *)
  let read_repo_checked ~on_commit s =
    let commit = ref None in
    let on_meta meta =
      let c = commit_of_meta meta in
      on_commit c;
      commit := Some c
    in
    let _, (_, h, rev_records) =
      star_read ~limits:repo_star_limits ~on_meta s
        ~init:(None, Lt_hash.empty (), [])
        ~f:(fun (prev, h, acc) { Star.key; value } ->
          let collection, rkey = parse_record_path key in
          check_order prev key key;
          let v = decode_record key value in
          let cid = Cid.create value in
          ( Some key,
            Space_commit.add h ~collection ~rkey cid,
            { collection; rkey; cid; value = v } :: acc ))
    in
    let commit = Option.get !commit in
    if not (Space_commit.matches h commit) then
      fail "records do not match the commit data";
    (commit, List.rev rev_records)

  let read_repo s = read_repo_checked ~on_commit:ignore s

  let verify_repo ~space ~repo enc headers s =
    read_repo_checked s ~on_commit:(fun commit ->
        try Space_mac.verify_commit ~space ~repo enc headers commit
        with Space_commit.Invalid msg -> fail msg)

  (* ---- Incremental sync ---- *)

  type head = { rev : string; state : string }

  type op_entry = {
    op_rev : string;
    op_collection : string;
    op_rkey : string;
    op_cid : Cid.t option;
    op_prev : Cid.t option;
    op_value : Yojson.Safe.t option;
  }

  (* [listRepoOps#opEntry]: every field but [value] is required, [cid]
     and [prev] as a CID or null. *)
  let parse_op_entry json =
    let fields =
      match json with
      | `Assoc fs -> fs
      | _ -> fail "invalid opEntry: expected an object"
    in
    let get k =
      match List.assoc_opt k fields with
      | Some v -> v
      | None -> fail ("invalid opEntry: missing " ^ k)
    in
    let string_field k valid what =
      match get k with
      | `String s when valid s -> s
      | _ -> fail ("invalid opEntry: " ^ k ^ " must be " ^ what)
    in
    let cid_field k =
      match get k with
      | `Null -> None
      | `String s -> (
          match Cid.of_string s with
          | c -> Some c
          | exception _ -> fail ("invalid opEntry: " ^ k ^ " is not a CID"))
      | _ -> fail ("invalid opEntry: " ^ k ^ " must be a CID or null")
    in
    {
      op_rev = string_field "rev" Tid.Tid.is_valid "a TID";
      op_collection = string_field "collection" Syntax.is_valid_nsid "an NSID";
      op_rkey = string_field "rkey" Syntax.is_valid_record_key "a record key";
      op_cid = cid_field "cid";
      op_prev = cid_field "prev";
      op_value =
        (match List.assoc_opt "value" fields with
        | None | Some `Null -> None
        | Some v -> Some v);
    }

  type change = {
    collection : string;
    rkey : string;
    cid : Cid.t option;
    prev : Cid.t option;
    record : Yojson.Safe.t option;
  }

  type changes = { commit : Space_commit.t; head : head; changes : change list }

  let head_of_records ~rev (records : record list) =
    let h =
      Space_commit.of_records
        (List.map (fun (r : record) -> (r.collection, r.rkey, r.cid)) records)
    in
    { rev; state = Lt_hash.state h }

  let cid_opt_equal a b =
    match (a, b) with
    | None, None -> true
    | Some x, Some y -> Cid.equal x y
    | _ -> false

  let apply_ops ~head ~lookup ~commit ops =
    let h = ref (Lt_hash.of_state head.state) in
    (* path -> change, in first-seen order *)
    let order = ref [] in
    let tbl = Hashtbl.create 16 in
    let rev = ref head.rev in
    List.iter
      (fun op ->
        if
          String.compare op.op_rev head.rev <= 0
          || String.compare op.op_rev !rev < 0
        then gap "operations are out of order";
        rev := op.op_rev;
        let path = record_path ~collection:op.op_collection ~rkey:op.op_rkey in
        let existing = Hashtbl.find_opt tbl path in
        let current =
          match existing with
          | Some (c : change) -> c.cid
          | None -> lookup op.op_collection op.op_rkey
        in
        if not (cid_opt_equal op.op_prev current) then
          gap ("diverged at " ^ path);
        (match op.op_value with
        | Some v -> (
            let encoded =
              try Dag_cbor.encode (Dag_cbor.of_yojson v)
              with Dag_cbor.Decode_error _ | Failure _ ->
                fail ("record " ^ path ^ " failed verification")
            in
            match op.op_cid with
            | Some cid when Cid.equal (Cid.create encoded) cid -> ()
            | _ -> fail ("record " ^ path ^ " failed verification"))
        | None -> ());
        h :=
          Space_commit.apply_op !h
            {
              Space_commit.collection = op.op_collection;
              rkey = op.op_rkey;
              cid = op.op_cid;
              prev = op.op_prev;
            };
        if existing = None then order := path :: !order;
        Hashtbl.replace tbl path
          {
            collection = op.op_collection;
            rkey = op.op_rkey;
            cid = op.op_cid;
            prev = (match existing with Some c -> c.prev | None -> op.op_prev);
            record = op.op_value;
          })
      ops;
    if not (Space_commit.matches !h commit) then gap "diverged from its commit";
    let changes =
      List.rev !order
      |> List.map (Hashtbl.find tbl)
      |> List.filter (fun (c : change) -> c.cid <> None || c.prev <> None)
    in
    { commit; head = { rev = commit.rev; state = Lt_hash.state !h }; changes }

  (* ---- Space meta archives ---- *)

  let space_meta_star_type = "atproto-space-meta"
  let space_meta_version = 1
  let policy_key = "policy"
  let writer_prefix = "writer/"

  let space_meta_limits =
    {
      Star.max_meta_length = Some (64 * 1024);
      max_key_length = Some (4 * 1024);
      max_value_length = Some (1024 * 1024);
    }

  type writer = {
    did : string;
    repo_rev : string;
    data : string;
    space_rev : string;
  }

  type meta_archive = {
    space : string;
    policy : Dag_cbor.value;
    policy_state : (string * Dag_cbor.value) list;
    writers : writer list;
  }

  let starts_with ~prefix s =
    String.length s >= String.length prefix
    && String.sub s 0 (String.length prefix) = prefix

  let sort_pairs =
    List.sort (fun (a : Star.pair) b -> String.compare a.key b.key)

  let write_space_meta (a : meta_archive) =
    let meta =
      Dag_cbor.Map
        [
          ("$type", Dag_cbor.Text space_meta_star_type);
          ("ver", Dag_cbor.Int space_meta_version);
          ("space", Dag_cbor.Text a.space);
        ]
    in
    let pair key v = { Star.key; value = Dag_cbor.encode v } in
    let state = List.map (fun (k, v) -> pair k v) a.policy_state in
    let writers =
      List.map
        (fun w ->
          pair (writer_prefix ^ w.did)
            (Dag_cbor.Map
               [
                 ("repoRev", Dag_cbor.Text w.repo_rev);
                 ("data", Dag_cbor.Bytes w.data);
                 ("spaceRev", Dag_cbor.Text w.space_rev);
               ]))
        a.writers
    in
    Star.write ~meta
      ((pair policy_key a.policy :: sort_pairs state) @ sort_pairs writers)

  let section_of key =
    if key = policy_key then 0
    else if starts_with ~prefix:writer_prefix key then 2
    else 1

  let read_space_meta s =
    let meta, (_, _, policy, state, writers) =
      star_read ~limits:space_meta_limits s ~init:(-1, None, None, [], [])
        ~f:(fun (section, prev, policy, state, writers) { Star.key; value } ->
          let sec = section_of key in
          let prev =
            if sec <> section then (
              if sec < section then fail ("section out of order at " ^ key);
              None)
            else prev
          in
          (match prev with
          | Some p when String.compare key p <= 0 ->
              fail ("duplicate or out-of-order key: " ^ key)
          | _ -> ());
          let v =
            match Dag_cbor.decode value with
            | Dag_cbor.Map _ as m -> m
            | _ -> fail ("value at " ^ key ^ " is not a map")
            | exception (Dag_cbor.Decode_error _ | Failure _) ->
                fail ("invalid cbor at " ^ key)
          in
          match sec with
          | 0 -> (sec, Some key, Some v, state, writers)
          | 1 -> (sec, Some key, policy, (key, v) :: state, writers)
          | _ ->
              let did =
                String.sub key
                  (String.length writer_prefix)
                  (String.length key - String.length writer_prefix)
              in
              if not (Syntax.is_valid_did did) then
                fail ("invalid DID in writer key: " ^ key);
              let fields = Dag_cbor.get_map v in
              let text k =
                match Dag_cbor.find k fields with
                | Some (Dag_cbor.Text t) when Tid.Tid.is_valid t -> t
                | _ -> fail ("invalid writer: " ^ k)
              in
              let data =
                match Dag_cbor.find "data" fields with
                | Some (Dag_cbor.Bytes b) -> b
                | _ -> fail "invalid writer: data"
              in
              let w =
                {
                  did;
                  repo_rev = text "repoRev";
                  data;
                  space_rev = text "spaceRev";
                }
              in
              (sec, Some key, policy, state, w :: writers))
    in
    let space =
      match meta with
      | Dag_cbor.Map fields -> (
          (match List.assoc_opt "$type" fields with
          | Some (Dag_cbor.Text t) when t = space_meta_star_type -> ()
          | _ -> fail "invalid space meta archive metadata: $type");
          (match List.assoc_opt "ver" fields with
          | Some (Dag_cbor.Int v) when v = space_meta_version -> ()
          | _ -> fail "invalid space meta archive metadata: ver");
          match List.assoc_opt "space" fields with
          | Some (Dag_cbor.Text sp) when At_uri.Space.is_space_ref sp -> sp
          | _ -> fail "invalid space meta archive metadata: space")
      | _ -> fail "invalid space meta archive metadata"
    in
    let policy =
      match policy with Some p -> p | None -> fail "missing policy"
    in
    { space; policy; policy_state = List.rev state; writers = List.rev writers }
end
