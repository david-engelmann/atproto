open Hash
open Did_key
open Did_plc
open K256
open Syntax
open Base64url
open Xrpc
open Oauth
open Structured_field
open Space_mac

let ensure_rng = lazy (Mirage_crypto_rng_unix.use_default ())

(** Space tokens and credential use ({e experimental}), as merged in
    {{:https://github.com/bluesky-social/atproto/pull/6031}bluesky-social/atproto#6031}.

    Three JWT types:

    - {b delegation token} ([atproto-space-delegation+jwt], [kid
      "#atproto"], 60 s, single use): a user's PDS authorizes an app to
      request a space credential on the user's behalf
      ([com.atproto.space.getDelegationToken]). [sub] is the space ref,
      [aud] the space host ({!Space_credential.space_host_aud}).
    - {b space credential} ([atproto-space-credential+jwt], [kid
      "#atproto"], default 600 s, at most 3600 s): the space host's
      grant to read the space, bound to the holder's P-256 did:key in
      [cnf.kid]. It carries no [aud]: each use is bound to an audience
      DID by an RFC 9421 HTTP message signature ({!Space_credential.sign_headers}).
      Issued by [com.atproto.space.authorizeSpaceSync].
    - {b client attestation} ([atproto-client-attestation+jwt], 60 s):
      an OAuth client's proof of identity to a space host, [iss] = [sub]
      = [client_id].

    A credential is presented with [Authorization: Atproto-Space-Credential
    <jwt>], [Atproto-Space-Audience: <did>] (the repo owner for repo
    methods, the space authority for space-host methods), and an
    [ecdsa-p256-sha256] signature tagged [atproto-space-credential]
    covering those two headers.

    This module mints and checks tokens offline. It does not run a space
    host. *)
module Space_credential : sig
  val delegation_typ : string
  val credential_typ : string
  val attestation_typ : string

  val atproto_kid : string
  (** ["#atproto"]: the [kid] of delegation tokens and credentials. *)

  val delegation_lifetime : int64

  val credential_lifetime : int64
  (** Default credential lifetime (600 s). *)

  val credential_max_age : int64
  (** Longest accepted credential lifetime (3600 s). *)

  val attestation_lifetime : int64
  val clock_skew_sec : int64

  type kind = [ `Delegation | `Credential | `Client_attestation ]
  type header = { alg : string; typ : string; kid : string option }

  type payload = {
    iss : string;
    sub : string;
    aud : string option;
    iat : int64;
    exp : int64;
    jti : string;
    cnf_kid : string option;  (** Credential key (P-256 did:key). *)
  }

  type t = { kind : kind; header : header; payload : payload; raw : string }
  type signer = [ `P256 of Mirage_crypto_ec.P256.Dsa.priv | `K256 of K256.priv ]

  exception Invalid of string

  val typ_of_kind : kind -> string

  val space_host_aud : string -> string
  (** [{spaceDid}#atproto_pds]: the audience of delegation tokens and
      client attestations. *)

  val is_expired : ?now:float -> ?leeway:int64 -> payload -> bool

  val parse : kind:kind -> string -> t
  (** Structural checks only (typ, kid, iss/sub/aud/jti/cnf, credential
      lifetime, attestation [iss = sub]). No signature check. *)

  val parse_delegation : string -> t
  val parse_credential : string -> t
  val parse_attestation : string -> t

  val verify :
    kind:kind ->
    keys:string list ->
    ?aud:string ->
    ?sub:string ->
    ?now:float ->
    string ->
    t
  (** {!parse}, then expiry (with [clock_skew_sec] to spare, except for
      client attestations), issued-in-the-future for credentials, [crit] /
      [nbf] for client attestations, optional [aud] / [sub] equality, and an ES256 / ES256K
      signature by one of [keys] (did:key). *)

  val sign_delegation :
    sign:signer ->
    iss:string ->
    sub:string ->
    aud:string ->
    ?exp:int64 ->
    ?iat:int64 ->
    ?jti:string ->
    ?now:float ->
    unit ->
    string

  val sign_credential :
    sign:signer ->
    iss:string ->
    sub:string ->
    key_id:string ->
    ?exp:int64 ->
    ?iat:int64 ->
    ?jti:string ->
    ?now:float ->
    unit ->
    string
  (** [key_id] is the holder's P-256 did:key ([cnf.kid]). Raises
      [Invalid] for a lifetime over {!credential_max_age}. *)

  val sign_attestation :
    sign:signer ->
    client_id:string ->
    aud:string ->
    ?kid:string ->
    ?exp:int64 ->
    ?iat:int64 ->
    ?jti:string ->
    ?now:float ->
    unit ->
    string

  (** {1 Credential use (RFC 9421)} *)

  val signature_tag : string
  (** [atproto-space-credential]. *)

  val signature_alg : string
  (** [ecdsa-p256-sha256]. *)

  val authorization : string -> string
  (** [Atproto-Space-Credential <jwt>]. *)

  type key = Mirage_crypto_ec.P256.Dsa.priv

  val generate_key : unit -> key
  (** Fresh P-256 credential key ([credentialKey] in
      [authorizeSpaceSync]). *)

  val key_did : key -> string

  val sign_headers :
    credential:string -> audience:string -> key -> (string * string) list
  (** [authorization], [atproto-space-audience], [signature-input], and
      [signature] headers presenting [credential] to [audience]. *)

  val verify_headers : key_id:string -> (string * string) list -> unit
  (** Host side: check the signature against the credential's
      [cnf.kid]. Raises [Invalid]. *)

  (** {1 Held credentials} *)

  type held = {
    token : string;
    key : key;
    renew_at : int64;  (** Unix seconds after which to renew. *)
    space_rev : string option;
  }

  val hold : ?space_rev:string -> key -> string -> held
  (** Check that [token] is a credential bound to [key]; renew 60 s
      before expiry (at most half its lifetime). *)

  val needs_renewal : ?now:float -> held -> bool
end = struct
  let delegation_typ = "atproto-space-delegation+jwt"
  let credential_typ = "atproto-space-credential+jwt"
  let attestation_typ = "atproto-client-attestation+jwt"
  let atproto_kid = "#atproto"
  let delegation_lifetime = 60L
  let credential_lifetime = 600L
  let credential_max_age = 3600L
  let attestation_lifetime = 60L
  let clock_skew_sec = 5L

  type kind = [ `Delegation | `Credential | `Client_attestation ]
  type header = { alg : string; typ : string; kid : string option }

  type payload = {
    iss : string;
    sub : string;
    aud : string option;
    iat : int64;
    exp : int64;
    jti : string;
    cnf_kid : string option;
  }

  type t = { kind : kind; header : header; payload : payload; raw : string }
  type signer = [ `P256 of Mirage_crypto_ec.P256.Dsa.priv | `K256 of K256.priv ]

  exception Invalid of string

  let fail msg = raise (Invalid msg)

  let typ_of_kind = function
    | `Delegation -> delegation_typ
    | `Credential -> credential_typ
    | `Client_attestation -> attestation_typ

  let space_host_aud space_did =
    if not (Syntax.is_valid_did space_did) then
      fail ("space host aud requires a DID, got " ^ space_did);
    space_did ^ "#atproto_pds"

  let json_string json field =
    match Yojson.Safe.Util.member field json with
    | `String s -> Some s
    | _ -> None

  (* Any finite JSON number, as upstream ([Number.isFinite]); fractions
     are truncated. *)
  let json_int64 json field =
    match Yojson.Safe.Util.member field json with
    | `Int n -> Some (Int64.of_int n)
    | `Intlit s -> Int64.of_string_opt s
    | `Float f when Float.is_finite f && Float.abs f < 9.2e18 ->
        Some (Int64.of_float f)
    | _ -> None

  let require_string json field =
    match json_string json field with
    | Some s when s <> "" -> s
    | _ -> fail ("missing token \"" ^ field ^ "\"")

  let ensure_space_ref label uri =
    if not (At_uri.Space.is_space_ref uri) then
      fail (label ^ " must be a space ref (at:space/{did}/{type}/{skey})")

  let ensure_did label did =
    if not (Syntax.is_valid_did did) then fail (label ^ " must be a DID")

  let ensure_p256_did_key label did =
    match Did_key.of_string did with
    | { Did_key.curve = Did_key.P256; _ } as k when Did_key.p256_pub k <> None
      ->
        ()
    | _ -> fail (label ^ " must be a P-256 did:key")
    | exception Failure _ -> fail (label ^ " must be a P-256 did:key")

  let is_expired ?(now = Unix.gettimeofday ()) ?(leeway = clock_skew_sec)
      (p : payload) =
    Int64.compare (Int64.sub (Int64.of_float now) leeway) p.exp >= 0

  (* A name given twice means one thing to a reader that keeps the first
     and another to one that keeps the last, so refuse it. *)
  let rec has_duplicate_names = function
    | `Assoc fields ->
        let names = List.sort String.compare (List.map fst fields) in
        let rec twice = function
          | a :: (b :: _ as rest) -> String.equal a b || twice rest
          | _ -> false
        in
        twice names || List.exists (fun (_, v) -> has_duplicate_names v) fields
    | `List items -> List.exists has_duplicate_names items
    | _ -> false

  let decode_json_part label b64 =
    let json =
      try Yojson.Safe.from_string (Base64url.decode b64)
      with _ -> fail ("could not parse token " ^ label)
    in
    if has_duplicate_names json then
      fail (Printf.sprintf "token %s has the same name twice" label);
    json

  let parse ~kind jwt : t =
    let header_b64, payload_b64, _ =
      try Oauth.split_jwt jwt with Failure msg -> fail msg
    in
    let hj = decode_json_part "header" header_b64 in
    let pj = decode_json_part "payload" payload_b64 in
    let typ = Option.value (json_string hj "typ") ~default:"" in
    let expected = typ_of_kind kind in
    if typ <> expected then
      fail (Printf.sprintf "wrong token type: expected %S, got %S" expected typ);
    let alg =
      match json_string hj "alg" with
      | Some a when a <> "" -> a
      | _ -> fail "missing token \"alg\""
    in
    let kid = json_string hj "kid" in
    (match kind with
    | `Delegation | `Credential ->
        if kid <> Some atproto_kid then
          fail
            (Printf.sprintf "wrong token \"kid\": expected %S, got %S"
               atproto_kid
               (Option.value kid ~default:""))
    | `Client_attestation -> ());
    let iss = require_string pj "iss" in
    let sub = require_string pj "sub" in
    let aud = json_string pj "aud" in
    let exp =
      match json_int64 pj "exp" with
      | Some e -> e
      | None -> fail "missing token \"exp\""
    in
    let iat = Option.value (json_int64 pj "iat") ~default:0L in
    let jti =
      match json_string pj "jti" with
      | Some j when j <> "" -> j
      | _ -> fail "a space token requires a \"jti\""
    in
    let cnf_kid =
      match Yojson.Safe.Util.member "cnf" pj with
      | `Assoc _ as cnf -> json_string cnf "kid"
      | _ -> None
    in
    let require_aud () =
      match aud with
      | Some a when a <> "" -> ()
      | _ -> fail "missing token \"aud\""
    in
    (match kind with
    | `Delegation ->
        ensure_did "delegation iss" iss;
        ensure_space_ref "delegation sub" sub;
        require_aud ()
    | `Credential ->
        ensure_did "credential iss" iss;
        ensure_space_ref "credential sub" sub;
        (match cnf_kid with
        | Some k when Syntax.is_valid_did k -> ()
        | _ -> fail "missing token \"cnf.kid\"");
        if
          json_int64 pj "iat" = None
          || exp <= iat
          || Int64.sub exp iat > credential_max_age
        then fail "invalid space credential lifetime"
    | `Client_attestation ->
        require_aud ();
        if iss <> sub then
          fail
            "client attestation \"iss\" and \"sub\" must both be the client_id");
    {
      kind;
      header = { alg; typ; kid };
      payload = { iss; sub; aud; iat; exp; jti; cnf_kid };
      raw = jwt;
    }

  let parse_delegation = parse ~kind:`Delegation
  let parse_credential = parse ~kind:`Credential
  let parse_attestation = parse ~kind:`Client_attestation

  (* What upstream leaves to [jose] for an attestation: no [crit]
     extensions, [iat] and [nbf] are numbers, and [nbf] has passed. *)
  let check_attestation ~now jwt =
    let header_b64, payload_b64, _ = Oauth.split_jwt jwt in
    let header = decode_json_part "header" header_b64 in
    let payload = decode_json_part "payload" payload_b64 in
    if Yojson.Safe.Util.member "crit" header <> `Null then
      fail "client attestation uses an unsupported extension";
    let time field =
      match payload with
      | `Assoc fields -> (
          match List.assoc_opt field fields with
          | None -> None
          | Some (`Int n) -> Some (float_of_int n)
          | Some (`Intlit s) -> float_of_string_opt s
          | Some (`Float f) -> Some f
          | Some _ ->
              fail
                (Printf.sprintf "client attestation %S must be a number" field))
      | _ -> None
    in
    ignore (time "iat");
    match time "nbf" with
    | Some nbf when nbf > Float.of_int (int_of_float now) ->
        fail "client attestation is not valid yet"
    | _ -> ()

  let verify ~kind ~keys ?aud ?sub ?(now = Unix.gettimeofday ()) jwt =
    let token = parse ~kind jwt in
    let now_i = Int64.of_float now in
    (* Upstream allows no clock skew for attestations. *)
    let leeway =
      if kind = `Client_attestation then (
        check_attestation ~now jwt;
        0L)
      else clock_skew_sec
    in
    if
      kind = `Credential
      && Int64.compare token.payload.iat (Int64.add now_i clock_skew_sec) > 0
    then fail "space credential issued in the future";
    if is_expired ~now ~leeway token.payload then fail "token expired";
    (match aud with
    | Some a when token.payload.aud <> Some a ->
        fail "token audience does not match this service"
    | _ -> ());
    (match sub with
    | Some s when token.payload.sub <> s ->
        fail "token subject does not match the requested space"
    | _ -> ());
    (* A space host only accepts credentials its authority issued. *)
    (if kind = `Credential then
       match At_uri.Space.ref_of_string token.payload.sub with
       | s when s.space_did = token.payload.iss -> ()
       | _ | (exception At_uri.Space.Invalid _) ->
           fail "space credential issuer is not the space authority");
    (* The header's [alg] must match the key type, as upstream
       [verifySignature ~jwtAlg]. *)
    let curve =
      match token.header.alg with
      | "ES256" -> Did_key.P256
      | "ES256K" -> Did_key.K256
      | alg -> fail ("could not verify token signature: unsupported alg " ^ alg)
    in
    let keys =
      List.filter
        (fun k ->
          match Did_key.of_string k with
          | d -> d.Did_key.curve = curve
          | exception _ -> false)
        keys
    in
    match
      try Xrpc.verify_service_sig ~keys jwt with Xrpc.Invalid msg -> fail msg
    with
    | `Valid -> token
    | `Unsupported_curve c -> fail ("token uses unsupported curve " ^ c)
    | `Invalid | `Missing -> fail "invalid token signature"

  let b64url_json json = Base64url.encode (Yojson.Safe.to_string json)

  let p256_sign priv digest =
    Lazy.force ensure_rng;
    let r, s = Mirage_crypto_ec.P256.Dsa.sign ~key:priv digest in
    r ^ Did_plc.low_s s

  let sign_bytes ~(sign : signer) unsigned =
    let digest = Hash.sha256 unsigned in
    match sign with
    | `P256 priv -> p256_sign priv digest
    | `K256 priv ->
        let r, s = K256.sign ~key:priv digest in
        r ^ s

  let alg_of_signer = function `P256 _ -> "ES256" | `K256 _ -> "ES256K"

  let mint ~kind ~sign ~iss ~sub ?aud ?cnf_kid ?kid ~lifetime ?exp ?iat ?jti
      ?(now = Unix.gettimeofday ()) () =
    let iat = Option.value iat ~default:(Int64.of_float now) in
    let exp = Option.value exp ~default:(Int64.add iat lifetime) in
    let jti = Option.value jti ~default:(Xrpc.random_jti ()) in
    let header =
      `Assoc
        ([
           ("alg", `String (alg_of_signer sign));
           ("typ", `String (typ_of_kind kind));
         ]
        @ match kid with Some k -> [ ("kid", `String k) ] | None -> [])
    in
    let payload =
      `Assoc
        ([ ("iss", `String iss); ("sub", `String sub) ]
        @ (match aud with Some a -> [ ("aud", `String a) ] | None -> [])
        @ (match cnf_kid with
          | Some k -> [ ("cnf", `Assoc [ ("kid", `String k) ]) ]
          | None -> [])
        @ [
            ("iat", `Intlit (Int64.to_string iat));
            ("exp", `Intlit (Int64.to_string exp));
            ("jti", `String jti);
          ])
    in
    let unsigned = b64url_json header ^ "." ^ b64url_json payload in
    unsigned ^ "." ^ Base64url.encode (sign_bytes ~sign unsigned)

  let sign_delegation ~sign ~iss ~sub ~aud ?exp ?iat ?jti ?now () =
    ensure_did "delegation iss" iss;
    ensure_space_ref "delegation sub" sub;
    mint ~kind:`Delegation ~sign ~iss ~sub ~aud ~kid:atproto_kid
      ~lifetime:delegation_lifetime ?exp ?iat ?jti ?now ()

  let sign_credential ~sign ~iss ~sub ~key_id ?exp ?iat ?jti
      ?(now = Unix.gettimeofday ()) () =
    ensure_did "credential iss" iss;
    ensure_space_ref "credential sub" sub;
    ensure_p256_did_key "credential cnf.kid" key_id;
    let iat_v = Option.value iat ~default:(Int64.of_float now) in
    let exp_v =
      Option.value exp ~default:(Int64.add iat_v credential_lifetime)
    in
    if exp_v <= iat_v || Int64.sub exp_v iat_v > credential_max_age then
      fail "invalid space credential lifetime";
    mint ~kind:`Credential ~sign ~iss ~sub ~cnf_kid:key_id ~kid:atproto_kid
      ~lifetime:credential_lifetime ~exp:exp_v ~iat:iat_v ?jti ~now ()

  (* [isValidUri] of [@atproto/syntax]. *)
  let is_valid_uri s =
    let n = String.length s in
    let is_alpha c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') in
    let is_space c =
      c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = '\012' || c = '\011'
    in
    n > 0
    && is_alpha s.[0]
    &&
    match String.index_opt s ':' with
    | None -> false
    | Some colon ->
        let scheme_ok = ref true in
        for i = 1 to colon - 1 do
          let c = s.[i] in
          if
            not
              (is_alpha c
              || (c >= '0' && c <= '9')
              || c = '+' || c = '.' || c = '-')
          then scheme_ok := false
        done;
        let rest = String.sub s (colon + 1) (n - colon - 1) in
        let rest =
          if String.length rest >= 2 && String.sub rest 0 2 = "//" then
            String.sub rest 2 (String.length rest - 2)
          else rest
        in
        !scheme_ok && rest <> ""
        && rest.[0] <> '/'
        && not (String.exists is_space rest)

  let sign_attestation ~sign ~client_id ~aud ?kid ?exp ?iat ?jti ?now () =
    if not (is_valid_uri client_id) then
      fail ("attestation client_id must be a URI: " ^ client_id);
    let kid = match kid with Some "" -> None | k -> k in
    mint ~kind:`Client_attestation ~sign ~iss:client_id ~sub:client_id ~aud ?kid
      ~lifetime:attestation_lifetime ?exp ?iat ?jti ?now ()

  (* ---- Credential use ---- *)

  let signature_tag = "atproto-space-credential"
  let signature_alg = "ecdsa-p256-sha256"
  let signature_label = "sig"
  let authorization jwt = "Atproto-Space-Credential " ^ jwt

  let components : Structured_field.item list =
    [
      (Structured_field.String "authorization", []);
      (Structured_field.String "atproto-space-audience", []);
    ]

  let signature_params =
    Structured_field.serialize_inner_list
      (components, [ ("tag", Structured_field.String signature_tag) ])

  type key = Mirage_crypto_ec.P256.Dsa.priv

  let generate_key () =
    Lazy.force ensure_rng;
    fst (Mirage_crypto_ec.P256.Dsa.generate ())

  let key_did key =
    let pub = Mirage_crypto_ec.P256.Dsa.pub_of_priv key in
    Did_key.to_string
      (Did_key.of_p256_octets
         (Mirage_crypto_ec.P256.Dsa.pub_to_octets ~compress:true pub))

  let sign_headers ~credential ~audience key =
    let authorization = authorization credential in
    let base =
      Space_mac.signature_base components
        [ authorization; audience ]
        signature_params
    in
    let signature = p256_sign key (Hash.sha256 base) in
    [
      ("authorization", authorization);
      ("atproto-space-audience", audience);
      ("signature-input", signature_label ^ "=" ^ signature_params);
      ( "signature",
        signature_label ^ "=:" ^ Base64url.encode_std ~pad:true signature ^ ":"
      );
    ]

  let verify_headers ~key_id headers =
    let get name =
      match Space_mac.header headers name with
      | Some v when v <> "" -> v
      | _ -> fail (Printf.sprintf "missing or malformed %S field" name)
    in
    let authorization = get "authorization" in
    let audience = get "atproto-space-audience" in
    let params, signature =
      try
        Space_mac.find_signature ~tag:signature_tag ~components
          ~alg:signature_alg ~key_id headers
      with Space_mac.Mac_error msg -> fail msg
    in
    let pub =
      match Did_key.of_string key_id with
      | k -> (
          match Did_key.p256_pub k with
          | Some p -> p
          | None -> fail "signature key must be a P-256 did:key")
      | exception Failure _ -> fail "signature key must be a P-256 did:key"
    in
    let base =
      Space_mac.signature_base components [ authorization; audience ] params
    in
    let ok =
      String.length signature = 64
      && Mirage_crypto_ec.P256.Dsa.verify ~key:pub
           (String.sub signature 0 32, String.sub signature 32 32)
           (Hash.sha256 base)
    in
    if not ok then fail "invalid HTTP message signature"

  (* ---- Held credentials ---- *)

  type held = {
    token : string;
    key : key;
    renew_at : int64;
    space_rev : string option;
  }

  let hold ?space_rev key token =
    let t = parse_credential token in
    if t.payload.cnf_kid <> Some (key_did key) then
      fail "space credential is not bound to the requested key";
    let margin =
      min 60L (Int64.div (Int64.sub t.payload.exp t.payload.iat) 2L)
    in
    { token; key; renew_at = Int64.sub t.payload.exp margin; space_rev }

  let needs_renewal ?(now = Unix.gettimeofday ()) h =
    Int64.compare (Int64.of_float now) h.renew_at >= 0
end
