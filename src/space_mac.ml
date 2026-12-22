open Cid
open Dag_cbor
open Did_key
open Structured_field
open Space_commit

(** Space response MACs ({e experimental}), as merged in
    {{:https://github.com/bluesky-social/atproto/pull/6031}bluesky-social/atproto#6031}.

    A syncer reading another account's space repo asks the repo host for
    a MAC with an [Accept-Signature] header (RFC 9421 §5.1). The key is a
    per-request shared secret from the HPKE secret-export construction
    (RFC 9180 §6.2) with DHKEM(P-256, HKDF-SHA256), HKDF-SHA256 and the
    export-only AEAD, [info = "atproto-mac"] and an empty exporter
    context: the syncer encapsulates to the author's [#atproto_kem] key
    with a fresh ephemeral P-256 key (the [keyid] "key share"), and the
    host decapsulates with the author's KEM keypair.

    The host answers with an [Atproto-Space-Commit] or
    [Atproto-Space-Record] structured-field header describing what it
    returned, and an [hmac-sha256] HTTP message signature covering that
    header ([;sf]). Since the syncer could have computed the MAC itself,
    leaked space data carries no proof of authorship.

    Host-side helpers ({!Space_mac.decapsulate}, {!Space_mac.create_commit_headers},
    {!Space_mac.create_record_headers}) exist for tests and for anyone building a
    host; this library does not run one. *)
module Space_mac : sig
  exception Kem_error of string
  exception Mac_error of string

  (** {1 KEM} *)

  type encapsulation = {
    key_share : string;  (** Ephemeral P-256 public key as a did:key. *)
    shared_secret : string;  (** 32 bytes. *)
  }

  type kem_keypair

  val kem_keypair_of_octets : string -> kem_keypair
  (** P-256 private scalar (32 bytes). Raises [Kem_error]. *)

  val kem_keypair_generate : unit -> kem_keypair

  val kem_key_did : kem_keypair -> string
  (** Public key as a (compressed) P-256 did:key. *)

  val encapsulate : string -> encapsulation
  (** Syncer side: fresh key share and shared secret for the author's
      [#atproto_kem] did:key. Use a new one for every request. Raises
      [Kem_error] if the key is not a P-256 did:key. *)

  val decapsulate : kem_keypair -> key_share:string -> string
  (** Repo-host side: the same shared secret from the syncer's key
      share. Raises [Kem_error]. *)

  val hkdf_extract : salt:string -> string -> string
  val hkdf_expand : prk:string -> info:string -> int -> string

  (** {1 RFC 9421 helpers (shared with space credentials)} *)

  type headers = (string * string) list
  (** Header names compare case-insensitively. *)

  val header : headers -> string -> string option
  (** Case-insensitive; repeated field lines are combined with [", "]. *)

  val signature_base :
    Structured_field.item list -> string list -> string -> string
  (** [signature_base components values params]: one
      [<component>: <value>] line per covered component, then
      ["@signature-params": <params>], joined with LF. *)

  val find_signature :
    tag:string ->
    components:Structured_field.item list ->
    alg:string ->
    key_id:string ->
    headers ->
    string * string
  (** The one signature tagged [tag] in [Signature-Input] /
      [Signature]: [(serialized signature params, signature bytes)].
      Checks it covers exactly [components] in order and that [alg] /
      [keyid], if present, match. Raises [Mac_error]. *)

  (** {1 MAC profiles} *)

  type profile = Commit | Record

  val profile_tag : profile -> string
  (** [atproto-space-commit] / [atproto-space-record]; also the name of
      the covered response header. *)

  val alg : string
  (** [hmac-sha256]. *)

  val format_request : profile -> key_share:string -> string
  (** [Accept-Signature] value, e.g.
      [mac=("atproto-space-commit";sf);keyid="did:key:zDna...";tag="atproto-space-commit"]. *)

  type request = {
    label : string;
    key_share : string;
    signature_params : string;
  }

  val parse_request : profile -> string option -> request option
  (** Host side: the request tagged for [profile] in an
      [Accept-Signature] value, or [None]. Raises [Mac_error] if it
      asks for something the host cannot fulfil. *)

  val commit_header : Space_commit.t -> string
  (** [Atproto-Space-Commit] value:
      [ver=1, repo="...", space="...", rev="...", data=:...:]. *)

  val record_header : uri:string -> cid:Cid.t -> string
  (** [Atproto-Space-Record] value: [uri="...", cid="..."]. *)

  val create_commit_headers :
    Space_commit.t -> request -> shared_secret:string -> headers

  val create_record_headers :
    uri:string -> cid:Cid.t -> request -> shared_secret:string -> headers

  (** {1 Verification (syncer side)} *)

  val verify_commit :
    space:string ->
    repo:string ->
    encapsulation ->
    headers ->
    Space_commit.t ->
    unit
  (** Check the commit is for [space] / [repo] with version 1
      ([Space_commit.Invalid] otherwise), then its MAC ([Mac_error]). *)

  val verify_record :
    uri:string ->
    encapsulation ->
    headers ->
    response_uri:string ->
    cid:string ->
    value:Yojson.Safe.t ->
    unit
  (** [getRecord] response check: [response_uri] must be the requested
      [uri], the MAC must cover [uri] and [cid], and [value] must encode
      (DRISL) to [cid]. Raises [Mac_error] or [Space_commit.Invalid]. *)
end = struct
  exception Kem_error of string
  exception Mac_error of string

  let kem_fail msg = raise (Kem_error msg)
  let mac_fail msg = raise (Mac_error msg)
  let ensure_rng = lazy (Mirage_crypto_rng_unix.use_default ())

  type encapsulation = { key_share : string; shared_secret : string }

  type kem_keypair = {
    secret : Mirage_crypto_ec.P256.Dh.secret;
    public_uncompressed : string;
  }

  (* ---- HKDF-SHA256 (RFC 5869) ---- *)

  let hmac ~key data = Digestif.SHA256.(to_raw_string (hmac_string ~key data))
  let hkdf_extract ~salt ikm = hmac ~key:salt ikm

  let hkdf_expand ~prk ~info len =
    let b = Buffer.create len in
    let rec go prev i =
      if Buffer.length b < len then (
        let t = hmac ~key:prk (prev ^ info ^ String.make 1 (Char.chr i)) in
        Buffer.add_string b t;
        go t (i + 1))
    in
    go "" 1;
    Buffer.sub b 0 len

  let uint16be n =
    String.init 2 (fun i -> Char.chr ((n lsr (8 * (1 - i))) land 0xff))

  (* ---- KEM ---- *)

  let hpke_version = "HPKE-v1"
  let kem_id = "KEM" ^ uint16be 0x0010
  let suite_id = "HPKE" ^ uint16be 0x0010 ^ uint16be 0x0001 ^ uint16be 0xffff
  let hpke_info = "atproto-mac"

  let labeled_extract id ~salt label ikm =
    hkdf_extract ~salt (hpke_version ^ id ^ label ^ ikm)

  let labeled_expand id ~prk label info len =
    hkdf_expand ~prk ~info:(uint16be len ^ hpke_version ^ id ^ label ^ info) len

  let derive_shared_secret ~dh ~enc ~author =
    let eae_prk = labeled_extract kem_id ~salt:"" "eae_prk" dh in
    let kem_secret =
      labeled_expand kem_id ~prk:eae_prk "shared_secret" (enc ^ author) 32
    in
    let psk_id_hash = labeled_extract suite_id ~salt:"" "psk_id_hash" "" in
    let info_hash = labeled_extract suite_id ~salt:"" "info_hash" hpke_info in
    let context = "\x00" ^ psk_id_hash ^ info_hash in
    let secret = labeled_extract suite_id ~salt:kem_secret "secret" "" in
    let exporter_secret =
      labeled_expand suite_id ~prk:secret "exp" context 32
    in
    labeled_expand suite_id ~prk:exporter_secret "sec" "" 32

  let uncompressed_of_did_key did =
    let k =
      try Did_key.of_string did
      with Failure msg -> kem_fail ("invalid KEM key: " ^ msg)
    in
    match Did_key.p256_pub k with
    | Some pub ->
        (* One spelling per key: compressed, as {!Did_key.of_p256_octets}. *)
        let compressed =
          Mirage_crypto_ec.P256.Dsa.pub_to_octets ~compress:true pub
        in
        if Did_key.to_string (Did_key.of_p256_octets compressed) <> did then
          kem_fail "invalid KEM key";
        Mirage_crypto_ec.P256.Dsa.pub_to_octets ~compress:false pub
    | None ->
        if k.curve = Did_key.P256 then kem_fail "invalid KEM key"
        else kem_fail "KEM key must be a P-256 did:key"

  let did_of_uncompressed raw =
    match Mirage_crypto_ec.P256.Dsa.pub_of_octets raw with
    | Ok pub ->
        Did_key.to_string
          (Did_key.of_p256_octets
             (Mirage_crypto_ec.P256.Dsa.pub_to_octets ~compress:true pub))
    | Error _ -> kem_fail "invalid P-256 public key"

  let ecdh secret peer_uncompressed =
    match Mirage_crypto_ec.P256.Dh.key_exchange secret peer_uncompressed with
    | Ok shared -> shared
    | Error _ -> kem_fail "P-256 key exchange failed"

  let kem_keypair_of_octets octets =
    match Mirage_crypto_ec.P256.Dh.secret_of_octets ~compress:false octets with
    | Ok (secret, public_uncompressed) -> { secret; public_uncompressed }
    | Error _ -> kem_fail "invalid P-256 private key"

  let kem_keypair_generate () =
    Lazy.force ensure_rng;
    let secret, public_uncompressed =
      Mirage_crypto_ec.P256.Dh.gen_key ~compress:false ()
    in
    { secret; public_uncompressed }

  let kem_key_did kp = did_of_uncompressed kp.public_uncompressed

  let encapsulate author_kem_key =
    let author = uncompressed_of_did_key author_kem_key in
    let eph = kem_keypair_generate () in
    let dh = ecdh eph.secret author in
    let enc = eph.public_uncompressed in
    {
      key_share = did_of_uncompressed enc;
      shared_secret = derive_shared_secret ~dh ~enc ~author;
    }

  let decapsulate kp ~key_share =
    let enc = uncompressed_of_did_key key_share in
    let dh = ecdh kp.secret enc in
    derive_shared_secret ~dh ~enc ~author:kp.public_uncompressed

  (* ---- RFC 9421 helpers ---- *)

  type headers = (string * string) list

  (* Repeated field lines combine with ", " (RFC 9110 section 5.3), as
     fetch's [Headers.get] does. *)
  let header (hs : headers) name =
    let name = String.lowercase_ascii name in
    match
      List.filter_map
        (fun (k, v) -> if String.lowercase_ascii k = name then Some v else None)
        hs
    with
    | [] -> None
    | vs -> Some (String.concat ", " vs)

  let signature_base components values params =
    let lines =
      List.map2
        (fun c v -> Structured_field.serialize_item c ^ ": " ^ String.trim v)
        components values
    in
    String.concat "\n" (lines @ [ "\"@signature-params\": " ^ params ])

  let parse_dict what = function
    | None -> mac_fail ("missing or malformed " ^ what ^ " header")
    | Some v -> (
        try Structured_field.parse_dictionary v
        with Structured_field.Parse_error _ ->
          mac_fail ("missing or malformed " ^ what ^ " header"))

  let members_with_tag (d : Structured_field.dictionary) tag =
    List.filter_map
      (fun (label, m) ->
        match m with
        | Structured_field.Inner_list ((_, ps) as il)
          when Structured_field.find "tag" ps
               = Some (Structured_field.String tag) ->
            Some (label, il)
        | _ -> None)
      d

  let format_components components =
    Structured_field.serialize_inner_list (components, [])

  let find_signature ~tag ~components ~alg ~key_id hs =
    let inputs, sigs =
      match (header hs "signature-input", header hs "signature") with
      | Some i, Some s -> (
          try
            ( Structured_field.parse_dictionary i,
              Structured_field.parse_dictionary s )
          with Structured_field.Parse_error _ ->
            mac_fail "missing or malformed signature headers")
      | _ -> mac_fail "missing or malformed signature headers"
    in
    let label, (items, ps) =
      match members_with_tag inputs tag with
      | [ x ] -> x
      | [] ->
          mac_fail
            (Printf.sprintf "missing or malformed signature with tag %S" tag)
      | _ -> mac_fail (Printf.sprintf "more than one signature with tag %S" tag)
    in
    let signature =
      match Structured_field.find label sigs with
      | Some (Structured_field.Item (Structured_field.Bytes b, [])) -> b
      | _ ->
          mac_fail
            (Printf.sprintf "missing or malformed signature with tag %S" tag)
    in
    let expected = format_components components in
    if format_components items <> expected then
      mac_fail ("signature must cover exactly " ^ expected ^ ", in order");
    (match Structured_field.find "alg" ps with
    | Some (Structured_field.String a) when a = alg -> ()
    | None -> ()
    | Some _ -> mac_fail ("signature algorithm must be " ^ alg));
    (match Structured_field.find "keyid" ps with
    | Some (Structured_field.String k) when k = key_id -> ()
    | None -> ()
    | Some _ -> mac_fail "signature keyid does not match the expected key");
    (Structured_field.serialize_inner_list (items, ps), signature)

  (* ---- MAC profiles ---- *)

  type profile = Commit | Record

  let profile_tag = function
    | Commit -> "atproto-space-commit"
    | Record -> "atproto-space-record"

  let alg = "hmac-sha256"
  let label = "mac"

  let components profile : Structured_field.item list =
    [
      ( Structured_field.String (profile_tag profile),
        [ ("sf", Structured_field.Boolean true) ] );
    ]

  let format_request profile ~key_share =
    label ^ "="
    ^ Structured_field.serialize_inner_list
        ( components profile,
          [
            ("keyid", Structured_field.String key_share);
            ("tag", Structured_field.String (profile_tag profile));
          ] )

  type request = {
    label : string;
    key_share : string;
    signature_params : string;
  }

  let parse_request profile value =
    match value with
    | None -> None
    | Some v -> (
        let d = parse_dict "Accept-Signature" (Some v) in
        match members_with_tag d (profile_tag profile) with
        | [] -> None
        | _ :: _ :: _ ->
            mac_fail
              (Printf.sprintf "more than one MAC requested with tag %S"
                 (profile_tag profile))
        | [ (lbl, (items, ps)) ] ->
            let expected = format_components (components profile) in
            if format_components items <> expected then
              mac_fail ("MAC must cover exactly " ^ expected);
            List.iter
              (fun (k, _) ->
                if not (List.mem k [ "keyid"; "tag"; "alg" ]) then
                  mac_fail ("unsupported MAC parameter: " ^ k))
              ps;
            (match Structured_field.find "alg" ps with
            | None | Some (Structured_field.String "hmac-sha256") -> ()
            | Some _ -> mac_fail ("MAC algorithm must be " ^ alg));
            let key_share =
              match Structured_field.find "keyid" ps with
              | Some (Structured_field.String k)
                when Syntax.Syntax.is_valid_did k ->
                  k
              | _ -> mac_fail "missing or malformed keyid"
            in
            Some
              {
                label = lbl;
                key_share;
                signature_params =
                  Structured_field.serialize_inner_list (items, ps);
              })

  let commit_header (c : Space_commit.t) =
    Structured_field.serialize_dictionary
      [
        ("ver", Structured_field.Item (Structured_field.Integer c.ver, []));
        ("repo", Structured_field.Item (Structured_field.String c.repo, []));
        ("space", Structured_field.Item (Structured_field.String c.space, []));
        ("rev", Structured_field.Item (Structured_field.String c.rev, []));
        ("data", Structured_field.Item (Structured_field.Bytes c.data, []));
      ]

  let record_header ~uri ~cid =
    Structured_field.serialize_dictionary
      [
        ("uri", Structured_field.Item (Structured_field.String uri, []));
        ( "cid",
          Structured_field.Item (Structured_field.String (Cid.to_string cid), [])
        );
      ]

  let create_headers profile covered (r : request) ~shared_secret =
    let base =
      signature_base (components profile) [ covered ] r.signature_params
    in
    let mac = hmac ~key:shared_secret base in
    [
      (profile_tag profile, covered);
      ("signature-input", r.label ^ "=" ^ r.signature_params);
      ( "signature",
        r.label ^ "=:" ^ Base64url.Base64url.encode_std ~pad:true mac ^ ":" );
    ]

  let create_commit_headers c r ~shared_secret =
    create_headers Commit (commit_header c) r ~shared_secret

  let create_record_headers ~uri ~cid r ~shared_secret =
    create_headers Record (record_header ~uri ~cid) r ~shared_secret

  let timing_safe_equal a b =
    String.length a = String.length b
    &&
    let diff = ref 0 in
    String.iteri
      (fun i c -> diff := !diff lor (Char.code c lxor Char.code b.[i]))
      a;
    !diff = 0

  (* Check the MAC for [profile]; return the covered header's fields. *)
  let verify_mac profile (enc : encapsulation) hs =
    let comps = components profile in
    let params, signature =
      find_signature ~tag:(profile_tag profile) ~components:comps ~alg
        ~key_id:enc.key_share hs
    in
    let value = header hs (profile_tag profile) in
    let fields = parse_dict (profile_tag profile) value in
    (* [;sf] covers the field as re-serialized from its parsed form; byte
       sequences keep their received text, as upstream. *)
    let base =
      signature_base comps
        [ Structured_field.reserialize_dictionary (Option.get value) ]
        params
    in
    if not (timing_safe_equal (hmac ~key:enc.shared_secret base) signature) then
      mac_fail "MAC does not match";
    fields

  let bare fields key =
    match Structured_field.find key fields with
    | Some (Structured_field.Item (v, _)) -> Some v
    | _ -> None

  let verify_commit ~space ~repo enc hs (c : Space_commit.t) =
    Space_commit.check ~space ~repo c;
    let f = verify_mac Commit enc hs in
    let ok =
      bare f "ver" = Some (Structured_field.Integer c.ver)
      && bare f "repo" = Some (Structured_field.String c.repo)
      && bare f "space" = Some (Structured_field.String c.space)
      && bare f "rev" = Some (Structured_field.String c.rev)
      && bare f "data" = Some (Structured_field.Bytes c.data)
    in
    if not ok then mac_fail "commit does not match its MAC"

  let verify_record ~uri enc hs ~response_uri ~cid ~value =
    let fail msg = raise (Space_commit.Invalid msg) in
    if response_uri <> uri then
      fail ("record is not the one requested: " ^ response_uri);
    let cid_t =
      try Cid.of_string cid with _ -> fail ("invalid record cid: " ^ cid)
    in
    if cid_t.codec <> Cid.Dag_cbor then fail ("invalid record cid: " ^ cid);
    let f = verify_mac Record enc hs in
    if
      bare f "uri" <> Some (Structured_field.String response_uri)
      || bare f "cid" <> Some (Structured_field.String (Cid.to_string cid_t))
    then mac_fail "record does not match its MAC";
    let encoded =
      try Dag_cbor.encode (Dag_cbor.of_yojson value)
      with Dag_cbor.Decode_error msg | Failure msg ->
        fail ("record value is not DRISL: " ^ msg)
    in
    if not (Cid.equal (Cid.create encoded) cid_t) then
      fail "record value does not match its cid"
end
