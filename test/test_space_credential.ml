open OUnit2
open Atproto.Space_credential
open Atproto.Did_key
open Atproto.Base64url
open Atproto.Hash

let pp x = x
let space = "at:space/did:example:space/app.bsky.group/test"
let now = 1_800_000_000.

let p256 () =
  let priv, pub = Mirage_crypto_ec.P256.Dsa.generate () in
  let did =
    Did_key.to_string
      (Did_key.of_p256_octets
         (Mirage_crypto_ec.P256.Dsa.pub_to_octets ~compress:true pub))
  in
  (priv, did)

let () = Mirage_crypto_rng_unix.use_default ()
let issuer_priv, issuer_key = p256 ()

let decode_part jwt i =
  Yojson.Safe.from_string
    (Base64url.decode (List.nth (String.split_on_char '.' jwt) i))

let test_constants _ =
  assert_equal ~printer:pp "atproto-space-delegation+jwt"
    Space_credential.delegation_typ;
  assert_equal ~printer:pp "atproto-space-credential+jwt"
    Space_credential.credential_typ;
  assert_equal ~printer:pp "atproto-client-attestation+jwt"
    Space_credential.attestation_typ;
  assert_equal ~printer:pp "did:example:space#atproto_pds"
    (Space_credential.space_host_aud "did:example:space");
  assert_equal ~printer:pp "Atproto-Space-Credential abc"
    (Space_credential.authorization "abc")

let test_delegation _ =
  let aud = Space_credential.space_host_aud "did:example:space" in
  let jwt =
    Space_credential.sign_delegation ~sign:(`P256 issuer_priv)
      ~iss:"did:example:alice" ~sub:space ~aud ~now ()
  in
  let header = decode_part jwt 0 in
  assert_equal ~printer:Yojson.Safe.to_string (`String "#atproto")
    (Yojson.Safe.Util.member "kid" header);
  let t =
    Space_credential.verify ~kind:`Delegation ~keys:[ issuer_key ] ~aud
      ~sub:space ~now jwt
  in
  assert_equal (Int64.add t.payload.iat 60L) t.payload.exp;
  assert_raises
    (Space_credential.Invalid "token audience does not match this service")
    (fun () ->
      Space_credential.verify ~kind:`Delegation ~keys:[ issuer_key ]
        ~aud:"did:example:other#atproto_pds" ~now jwt);
  assert_raises (Space_credential.Invalid "token expired") (fun () ->
      Space_credential.verify ~kind:`Delegation ~keys:[ issuer_key ]
        ~now:(now +. 120.) jwt);
  let _, other_key = p256 () in
  assert_raises (Space_credential.Invalid "invalid token signature") (fun () ->
      Space_credential.verify ~kind:`Delegation ~keys:[ other_key ] ~now jwt);
  assert_raises
    (Space_credential.Invalid
       "wrong token type: expected \"atproto-space-credential+jwt\", got \
        \"atproto-space-delegation+jwt\"") (fun () ->
      Space_credential.parse_credential jwt)

let test_credential _ =
  let holder = Space_credential.generate_key () in
  let key_id = Space_credential.key_did holder in
  let jwt =
    Space_credential.sign_credential ~sign:(`P256 issuer_priv)
      ~iss:"did:example:space" ~sub:space ~key_id ~now ()
  in
  let payload = decode_part jwt 1 in
  assert_equal ~printer:Yojson.Safe.to_string
    (`Assoc [ ("kid", `String key_id) ])
    (Yojson.Safe.Util.member "cnf" payload);
  assert_equal ~printer:Yojson.Safe.to_string `Null
    (Yojson.Safe.Util.member "aud" payload);
  let t =
    Space_credential.verify ~kind:`Credential ~keys:[ issuer_key ] ~sub:space
      ~now jwt
  in
  assert_equal (Int64.add t.payload.iat 600L) t.payload.exp;
  assert_raises
    (Space_credential.Invalid "space credential issued in the future")
    (fun () ->
      Space_credential.verify ~kind:`Credential ~keys:[ issuer_key ]
        ~now:(now -. 60.) jwt);
  assert_raises (Space_credential.Invalid "invalid space credential lifetime")
    (fun () ->
      Space_credential.sign_credential ~sign:(`P256 issuer_priv)
        ~iss:"did:example:space" ~sub:space ~key_id ~iat:1L ~exp:3602L ());
  assert_raises
    (Space_credential.Invalid "credential cnf.kid must be a P-256 did:key")
    (fun () ->
      Space_credential.sign_credential ~sign:(`P256 issuer_priv)
        ~iss:"did:example:space" ~sub:space ~key_id:"did:example:nope" ());
  let held = Space_credential.hold ~space_rev:"3kbcq3p7ad400" holder jwt in
  assert_equal (Int64.sub t.payload.exp 60L) held.renew_at;
  assert_bool "fresh" (not (Space_credential.needs_renewal ~now held));
  assert_bool "renew" (Space_credential.needs_renewal ~now:(now +. 545.) held);
  let other = Space_credential.generate_key () in
  assert_raises
    (Space_credential.Invalid
       "space credential is not bound to the requested key") (fun () ->
      Space_credential.hold other jwt)

let test_attestation _ =
  let client_id = "https://app.example.com/client-metadata.json" in
  let jwt =
    Space_credential.sign_attestation ~sign:(`P256 issuer_priv) ~client_id
      ~aud:(Space_credential.space_host_aud "did:example:space")
      ~kid:"k1" ~now ()
  in
  let t = Space_credential.parse_attestation jwt in
  assert_equal ~printer:pp client_id t.payload.iss;
  assert_equal ~printer:pp client_id t.payload.sub;
  assert_equal (Some "k1") t.header.kid

(* A token signed as given, for shapes the minting functions refuse. *)
let forge ~header ~payload priv =
  let enc j = Base64url.encode (Yojson.Safe.to_string j) in
  let unsigned = enc header ^ "." ^ enc payload in
  let r, s = Mirage_crypto_ec.P256.Dsa.sign ~key:priv (Hash.sha256 unsigned) in
  unsigned ^ "." ^ Base64url.encode (r ^ Atproto.Did_plc.Did_plc.low_s s)

let delegation_payload ?(aud = `String "did:example:space#atproto_pds")
    ?(exp = `Int 1_800_000_060) () =
  `Assoc
    [
      ("iss", `String "did:example:alice");
      ("sub", `String space);
      ("aud", aud);
      ("iat", `Int 1_800_000_000);
      ("exp", exp);
      ("jti", `String "j");
    ]

let delegation_header alg =
  `Assoc
    [
      ("alg", `String alg);
      ("typ", `String Space_credential.delegation_typ);
      ("kid", `String "#atproto");
    ]

(* credential.ts parse / verify checks *)
let test_token_checks _ =
  let verify jwt =
    Space_credential.verify ~kind:`Delegation ~keys:[ issuer_key ] ~now jwt
  in
  let ok =
    forge
      ~header:(delegation_header "ES256")
      ~payload:(delegation_payload ()) issuer_priv
  in
  ignore (verify ok);
  (* the header alg must match the key type *)
  assert_raises (Space_credential.Invalid "invalid token signature") (fun () ->
      verify
        (forge
           ~header:(delegation_header "ES256K")
           ~payload:(delegation_payload ()) issuer_priv));
  assert_raises
    (Space_credential.Invalid
       "could not verify token signature: unsupported alg HS256") (fun () ->
      verify
        (forge
           ~header:(delegation_header "HS256")
           ~payload:(delegation_payload ()) issuer_priv));
  (* an empty aud is missing *)
  assert_raises (Space_credential.Invalid "missing token \"aud\"") (fun () ->
      verify
        (forge
           ~header:(delegation_header "ES256")
           ~payload:(delegation_payload ~aud:(`String "") ())
           issuer_priv));
  (* any finite number is a time *)
  let t =
    verify
      (forge
         ~header:(delegation_header "ES256")
         ~payload:(delegation_payload ~exp:(`Float 1_800_000_060.5) ())
         issuer_priv)
  in
  assert_equal 1_800_000_060L t.payload.exp;
  (* a credential must come from the space authority *)
  let key_id = Space_credential.key_did (Space_credential.generate_key ()) in
  let jwt =
    Space_credential.sign_credential ~sign:(`P256 issuer_priv)
      ~iss:"did:example:other" ~sub:space ~key_id ~now ()
  in
  assert_raises
    (Space_credential.Invalid
       "space credential issuer is not the space authority") (fun () ->
      Space_credential.verify ~kind:`Credential ~keys:[ issuer_key ] ~now jwt);
  (* attestations: the client_id must be a URI; an empty kid is omitted *)
  assert_raises
    (Space_credential.Invalid "attestation client_id must be a URI: my-app")
    (fun () ->
      Space_credential.sign_attestation ~sign:(`P256 issuer_priv)
        ~client_id:"my-app" ~aud:"did:example:space#atproto_pds" ());
  let jwt =
    Space_credential.sign_attestation ~sign:(`P256 issuer_priv)
      ~client_id:"http://localhost" ~aud:"did:example:space#atproto_pds" ~kid:""
      ()
  in
  assert_equal None (Space_credential.parse_attestation jwt).header.kid;
  (* jti values come from the CSPRNG *)
  let jti jwt =
    Yojson.Safe.Util.(to_string (member "jti" (decode_part jwt 1)))
  in
  let mint () =
    Space_credential.sign_attestation ~sign:(`P256 issuer_priv)
      ~client_id:"http://localhost" ~aud:"did:example:space#atproto_pds" ()
  in
  assert_equal ~printer:string_of_int 32 (String.length (jti (mint ())));
  assert_bool "fresh jti" (jti (mint ()) <> jti (mint ()))

(* What upstream leaves to jose for a client attestation. *)
let test_attestation_checks _ =
  let client_id = "https://app.example.com/client-metadata.json" in
  let verify ?(header = []) ?(iat = `Int 1_800_000_000)
      ?(exp = `Int 1_800_000_060) ?(claims = []) () =
    let header =
      `Assoc
        ([
           ("alg", `String "ES256");
           ("typ", `String Space_credential.attestation_typ);
           ("kid", `String "k1");
         ]
        @ header)
    in
    let payload =
      `Assoc
        ([
           ("iss", `String client_id);
           ("sub", `String client_id);
           ("aud", `String "did:example:space#atproto_pds");
           ("iat", iat);
           ("exp", exp);
           ("jti", `String "j");
         ]
        @ claims)
    in
    Space_credential.verify ~kind:`Client_attestation ~keys:[ issuer_key ] ~now
      (forge ~header ~payload issuer_priv)
  in
  let refuses msg f =
    assert_raises (Space_credential.Invalid msg) (fun () -> f ())
  in
  ignore (verify ());
  ignore (verify ~claims:[ ("nbf", `Int 1_800_000_000) ] ());
  refuses "client attestation is not valid yet"
    (verify ~claims:[ ("nbf", `Int 1_800_000_001) ]);
  refuses "client attestation \"nbf\" must be a number"
    (verify ~claims:[ ("nbf", `String "x") ]);
  refuses "client attestation \"iat\" must be a number"
    (verify ~iat:(`String "x"));
  refuses "token expired" (verify ~exp:(`Int 1_800_000_000));
  refuses "client attestation uses an unsupported extension"
    (verify ~header:[ ("crit", `List [ `String "b64" ]) ]);
  (* One reader would keep the first value, another the last. *)
  refuses "token payload has the same name twice"
    (verify ~claims:[ ("sub", `String "https://other.example.com") ]);
  refuses "token header has the same name twice"
    (verify ~header:[ ("alg", `String "none") ])

(* packages/space/src/http-signature.test.ts *)
let test_sign_headers _ =
  let key = Space_credential.generate_key () in
  let key_id = Space_credential.key_did key in
  let headers =
    Space_credential.sign_headers ~credential:"credential"
      ~audience:"did:example:repo" key
  in
  let input =
    "(\"authorization\" \
     \"atproto-space-audience\");tag=\"atproto-space-credential\""
  in
  assert_equal ~printer:pp "Atproto-Space-Credential credential"
    (List.assoc "authorization" headers);
  assert_equal ~printer:pp "did:example:repo"
    (List.assoc "atproto-space-audience" headers);
  assert_equal ~printer:pp ("sig=" ^ input)
    (List.assoc "signature-input" headers);
  let sig_header = List.assoc "signature" headers in
  let raw =
    Base64url.decode_std
      (String.sub sig_header 5 (String.length sig_header - 6))
  in
  assert_equal 64 (String.length raw);
  let base =
    "\"authorization\": Atproto-Space-Credential credential\n\
     \"atproto-space-audience\": did:example:repo\n\
     \"@signature-params\": " ^ input
  in
  let pub = Mirage_crypto_ec.P256.Dsa.pub_of_priv key in
  assert_bool "ieee-p1363 ecdsa over sha256(base)"
    (Mirage_crypto_ec.P256.Dsa.verify ~key:pub
       (String.sub raw 0 32, String.sub raw 32 32)
       (Hash.sha256 base));
  Space_credential.verify_headers ~key_id headers;
  let _, other = p256 () in
  assert_raises
    (Space_credential.Invalid "signature key must be a P-256 did:key")
    (fun () ->
      Space_credential.verify_headers
        ~key_id:"did:key:zQ3shokFTS3brHcDQrn82RUDfCZESWL1ZdCEJwekUDPQiYBme"
        headers);
  assert_raises (Space_credential.Invalid "invalid HTTP message signature")
    (fun () -> Space_credential.verify_headers ~key_id:other headers);
  let tampered =
    List.map
      (fun (k, v) ->
        if k = "atproto-space-audience" then (k, "did:example:other") else (k, v))
      headers
  in
  assert_raises (Space_credential.Invalid "invalid HTTP message signature")
    (fun () -> Space_credential.verify_headers ~key_id tampered);
  assert_raises
    (Space_credential.Invalid
       "missing or malformed \"atproto-space-audience\" field") (fun () ->
      Space_credential.verify_headers ~key_id
        (List.filter (fun (k, _) -> k <> "atproto-space-audience") headers))

let suite =
  "space_credential"
  >::: [
         "test_constants" >:: test_constants;
         "test_delegation" >:: test_delegation;
         "test_credential" >:: test_credential;
         "test_attestation" >:: test_attestation;
         "test_token_checks" >:: test_token_checks;
         "test_attestation_checks" >:: test_attestation_checks;
         "test_sign_headers" >:: test_sign_headers;
       ]

let () = run_test_tt_main suite
