open OUnit2
open Atproto.Oauth
open Atproto.Hash

(* RFC 7636 Appendix B *)
let rfc7636_verifier = "dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk"
let rfc7636_challenge = "E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM"

let rfc6979_p256_priv =
  Hash.hex_decode
    "c9afa9d845ba75166b5c215767b1d6934e50c3db36e89b127b8a622b120f6721"

let p256_pair () =
  match Mirage_crypto_ec.P256.Dsa.priv_of_octets rfc6979_p256_priv with
  | Error _ -> failwith "could not load RFC 6979 P-256 private key"
  | Ok priv -> (priv, Mirage_crypto_ec.P256.Dsa.pub_of_priv priv)

let test_pkce_rfc7636 _ =
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    rfc7636_challenge
    (Oauth.pkce_challenge rfc7636_verifier)

let test_pkce_rejects_short_verifier _ =
  OUnit2.assert_bool "short verifier accepted"
    (try
       ignore (Oauth.pkce_challenge "too-short");
       false
     with Failure _ -> true)

let test_pkce_s256_roundtrip _ =
  let pkce = Oauth.pkce_s256 ~verifier:rfc7636_verifier () in
  OUnit2.assert_equal "S256" pkce.method_;
  OUnit2.assert_equal rfc7636_challenge pkce.challenge

let test_generate_dpop_pair _ =
  let priv, pub = Oauth.generate_dpop_pair () in
  let proof =
    Oauth.dpop_proof ~priv ~pub ~htm:"POST"
      ~htu:"http://localhost:2583/oauth/par" ()
  in
  OUnit2.assert_bool "generated DPoP verifies" (Oauth.verify_dpop ~pub proof)

let test_dpop_sign_and_verify _ =
  let priv, pub = p256_pair () in
  let proof =
    Oauth.dpop_proof ~priv ~pub ~htm:"POST"
      ~htu:"https://bsky.social/oauth/token" ~jti:"test-jti" ~iat:1_700_000_000L
      ()
  in
  let claims = Oauth.parse_dpop proof in
  OUnit2.assert_equal ~printer:(fun x -> x) "dpop+jwt" claims.typ;
  OUnit2.assert_equal ~printer:(fun x -> x) "ES256" claims.alg;
  OUnit2.assert_equal ~printer:(fun x -> x) "POST" claims.htm;
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "https://bsky.social/oauth/token" claims.htu;
  OUnit2.assert_equal None claims.ath;
  OUnit2.assert_bool "DPoP signature must verify" (Oauth.verify_dpop ~pub proof);
  let tampered = proof ^ "x" in
  OUnit2.assert_bool "tampered DPoP accepted"
    (not (Oauth.verify_dpop ~pub tampered));
  let h, p, s = Oauth.split_jwt proof in
  let raw = Atproto.Base64url.Base64url.decode s in
  let r = String.sub raw 0 32 in
  let t = String.sub raw 32 32 in
  let high = Oauth.sub_be Oauth.p256_n t in
  let high_proof =
    h ^ "." ^ p ^ "." ^ Atproto.Base64url.Base64url.encode (r ^ high)
  in
  OUnit2.assert_bool "high-S DPoP accepted"
    (not (Oauth.verify_dpop ~pub high_proof))

let test_dpop_ath _ =
  let priv, pub = p256_pair () in
  let token = "example-access-token" in
  let ath = Oauth.ath_of_access_token token in
  let proof =
    Oauth.dpop_proof ~priv ~pub ~htm:"GET"
      ~htu:"https://pds.example/xrpc/com.atproto.repo.getRecord" ~ath
      ~jti:"ath-jti" ~iat:1L ()
  in
  let claims = Oauth.parse_dpop proof in
  OUnit2.assert_equal (Some ath) claims.ath;
  OUnit2.assert_bool "ath proof verifies" (Oauth.verify_dpop ~pub proof)

let client_id = "https://client.example/client-metadata.json"
let redirect_uri = "https://client.example/cb"

let sample_as_json =
  `Assoc
    [
      ("issuer", `String "https://bsky.social");
      ("authorization_endpoint", `String "https://bsky.social/oauth/authorize");
      ("token_endpoint", `String "https://bsky.social/oauth/token");
      ( "pushed_authorization_request_endpoint",
        `String "https://bsky.social/oauth/par" );
      ("response_types_supported", `List [ `String "code" ]);
      ( "grant_types_supported",
        `List [ `String "authorization_code"; `String "refresh_token" ] );
      ("code_challenge_methods_supported", `List [ `String "S256" ]);
      ( "token_endpoint_auth_methods_supported",
        `List [ `String "none"; `String "private_key_jwt" ] );
      ( "token_endpoint_auth_signing_alg_values_supported",
        `List [ `String "ES256" ] );
      ( "scopes_supported",
        `List
          [
            `String "atproto";
            `String "transition:generic";
            `String "transition:chat.bsky";
          ] );
      ("dpop_signing_alg_values_supported", `List [ `String "ES256" ]);
      ("require_pushed_authorization_requests", `Bool true);
      ("authorization_response_iss_parameter_supported", `Bool true);
      ("client_id_metadata_document_supported", `Bool true);
    ]

let test_par_and_token_shapes _ =
  let pkce = Oauth.pkce_s256 ~verifier:rfc7636_verifier () in
  let par =
    Oauth.pushed_authorization_body
      ~client_id:"https://client.example/client-metadata.json"
      ~redirect_uri:"https://client.example/cb" ~code_challenge:pkce.challenge
      ~state:"abc" ()
  in
  OUnit2.assert_equal (Some "S256") (List.assoc_opt "code_challenge_method" par);
  OUnit2.assert_equal (Some "atproto transition:generic")
    (List.assoc_opt "scope" par);
  let signup =
    Oauth.pushed_authorization_body
      ~client_id:"https://client.example/client-metadata.json"
      ~redirect_uri:"https://client.example/cb" ~code_challenge:pkce.challenge
      ~state:"abc" ~prompt:"create" ~login_hint:"alice.test" ()
  in
  OUnit2.assert_equal (Some "create") (List.assoc_opt "prompt" signup);
  OUnit2.assert_equal (Some "alice.test") (List.assoc_opt "login_hint" signup);
  let token =
    Oauth.token_body ~client_id:"https://client.example/client-metadata.json"
      ~redirect_uri:"https://client.example/cb" ~code:"authz-code"
      ~code_verifier:pkce.verifier ()
  in
  OUnit2.assert_equal (Some "authorization_code")
    (List.assoc_opt "grant_type" token);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "https://bsky.social/oauth/par" (Oauth.par_url ());
  let encoded = Oauth.form_encode par in
  OUnit2.assert_bool "form body includes challenge" (String.length encoded > 20)

let test_client_metadata_public _ =
  let meta =
    Oauth.public_metadata ~client_id ~redirect_uris:[ redirect_uri ]
      ~client_name:"Example" ()
  in
  Oauth.validate_metadata meta;
  let again = Oauth.metadata_of_json (Oauth.metadata_to_json meta) in
  OUnit2.assert_equal ~printer:(fun x -> x) client_id again.client_id;
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "none" again.token_endpoint_auth_method;
  OUnit2.assert_bool "dpop bound" again.dpop_bound_access_tokens;
  OUnit2.assert_bool "atproto"
    (Oauth.contains_scope ~scope:again.scope "atproto")

let test_client_metadata_confidential _ =
  let priv, pub = p256_pair () in
  let jwks = Oauth.jwks_of_pub pub in
  let meta =
    Oauth.confidential_metadata ~client_id ~redirect_uris:[ redirect_uri ] ~jwks
      ()
  in
  Oauth.validate_metadata meta;
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "private_key_jwt" meta.token_endpoint_auth_method;
  ignore priv

let test_client_metadata_rejects_private_jwk _ =
  let bad =
    Oauth.confidential_metadata ~client_id ~redirect_uris:[ redirect_uri ]
      ~jwks:
        (`Assoc
          [
            ( "keys",
              `List
                [
                  `Assoc
                    [
                      ("kty", `String "EC");
                      ("crv", `String "P-256");
                      ("x", `String "aa");
                      ("y", `String "bb");
                      ("d", `String "secret");
                    ];
                ] );
          ])
      ()
  in
  OUnit2.assert_bool "private d accepted"
    (try
       Oauth.validate_metadata bad;
       false
     with Failure _ -> true)

let test_localhost_client_metadata _ =
  let id =
    "http://localhost?redirect_uri=http://127.0.0.1:8080/cb&scope=atproto%20transition:generic"
  in
  let meta = Oauth.localhost_metadata id in
  Oauth.validate_metadata meta;
  OUnit2.assert_equal ~printer:(fun x -> x) "native" meta.application_type;
  OUnit2.assert_equal [ "http://127.0.0.1:8080/cb" ] meta.redirect_uris;
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "atproto transition:generic" meta.scope;
  let built =
    Oauth.loopback_client_id ~redirect_uri:"http://127.0.0.1:8080/cb"
      ~scope:"atproto transition:generic" ()
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "http://localhost?redirect_uri=http%3A%2F%2F127.0.0.1%3A8080%2Fcb&scope=atproto%20transition%3Ageneric"
    built;
  let again = Oauth.localhost_metadata built in
  OUnit2.assert_equal [ "http://127.0.0.1:8080/cb" ] again.redirect_uris;
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "atproto transition:generic" again.scope;
  let plus_id =
    "http://localhost?redirect_uri=http%3A%2F%2F127.0.0.1%3A8080%2Fcb&scope=atproto+transition%3Ageneric"
  in
  let plus_meta = Oauth.localhost_metadata plus_id in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "atproto transition:generic" plus_meta.scope;
  let default_built =
    Oauth.loopback_client_id ~redirect_uri:"http://127.0.0.1:8080/cb" ()
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    Oauth.default_scope (Oauth.localhost_metadata default_built).scope;
  let encoded =
    Oauth.form_encode
      [ ("client_id", built); ("scope", "atproto transition:generic") ]
  in
  let pairs = Oauth.parse_query_pairs encoded in
  OUnit2.assert_equal ~printer:(fun x -> x) built (List.assoc "client_id" pairs);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "atproto transition:generic" (List.assoc "scope" pairs);
  OUnit2.assert_equal ~printer:string_of_int 1
    (List.length (List.find_all (fun (k, _) -> k = "scope") pairs))

let test_origin_aware_oauth_urls _ =
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "http://localhost:2583/oauth/par"
    (Oauth.par_url ~scheme:"http" ~host:"localhost:2583" ());
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "http://localhost:2583/oauth/token"
    (Oauth.token_url_of_origin "http://localhost:2583/");
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "http://localhost:2583/.well-known/oauth-protected-resource"
    (Oauth.protected_resource_url ~scheme:"http" ~host:"localhost:2583" ());
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "http://localhost:2583/.well-known/oauth-authorization-server"
    (Oauth.authorization_server_url ~issuer:"http://localhost:2583" ());
  OUnit2.assert_bool "loopback issuer"
    (Oauth.is_loopback_http_issuer "http://localhost:2583");
  OUnit2.assert_bool "public http issuer accepted"
    (not (Oauth.is_loopback_http_issuer "http://example.com"))

let test_loopback_http_issuer_validates _ =
  let json =
    match sample_as_json with
    | `Assoc fields ->
        `Assoc
          (List.map
             (fun (k, v) ->
               if k = "issuer" then (k, `String "http://localhost:2583")
               else if k = "authorization_endpoint" then
                 (k, `String "http://localhost:2583/oauth/authorize")
               else if k = "token_endpoint" then
                 (k, `String "http://localhost:2583/oauth/token")
               else if k = "pushed_authorization_request_endpoint" then
                 (k, `String "http://localhost:2583/oauth/par")
               else (k, v))
             fields)
    | other -> other
  in
  let as_ = Oauth.parse_as_metadata json in
  Oauth.validate_as_metadata as_;
  OUnit2.assert_equal ~printer:(fun x -> x) "http://localhost:2583" as_.issuer

let test_public_http_issuer_rejected _ =
  let json =
    match sample_as_json with
    | `Assoc fields ->
        `Assoc
          (List.map
             (fun (k, v) ->
               if k = "issuer" then (k, `String "http://pds.example") else (k, v))
             fields)
    | other -> other
  in
  OUnit2.assert_bool "public http issuer accepted"
    (try
       Oauth.validate_as_metadata (Oauth.parse_as_metadata json);
       false
     with Failure _ -> true)

let test_as_and_resource_metadata _ =
  let as_ = Oauth.parse_as_metadata sample_as_json in
  Oauth.validate_as_metadata as_;
  OUnit2.assert_equal ~printer:(fun x -> x) "https://bsky.social" as_.issuer;
  let resource =
    Oauth.parse_resource_metadata
      (`Assoc
        [
          ("resource", `String "https://morel.us-east.host.bsky.network");
          ("authorization_servers", `List [ `String "https://bsky.social" ]);
        ])
  in
  OUnit2.assert_equal [ "https://bsky.social" ] resource.authorization_servers;
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "https://bsky.social/.well-known/oauth-protected-resource"
    (Oauth.protected_resource_url ());
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "https://bsky.social/.well-known/oauth-authorization-server"
    (Oauth.authorization_server_url ())

let test_as_metadata_rejects_missing_par _ =
  let bad =
    match sample_as_json with
    | `Assoc fields ->
        `Assoc
          (List.map
             (fun (k, v) ->
               if k = "require_pushed_authorization_requests" then
                 (k, `Bool false)
               else (k, v))
             fields)
    | _ -> sample_as_json
  in
  OUnit2.assert_bool "missing PAR accepted"
    (try
       Oauth.validate_as_metadata (Oauth.parse_as_metadata bad);
       false
     with Failure _ -> true)

let test_redirect_and_authorize_url _ =
  match
    Oauth.parse_redirect
      "https://client.example/cb?code=splendid&state=abc&iss=https%3A%2F%2Fbsky.social"
  with
  | Oauth.Authorized { code; state; iss } ->
      OUnit2.assert_equal ~printer:(fun x -> x) "splendid" code;
      OUnit2.assert_equal ~printer:(fun x -> x) "abc" state;
      OUnit2.assert_equal (Some "https://bsky.social") iss;
      Oauth.expect_state ~expected:"abc" (Oauth.Authorized { code; state; iss });
      Oauth.expect_issuer ~expected:"https://bsky.social"
        (Oauth.Authorized { code; state; iss });
      let url =
        Oauth.authorize_redirect_url
          ~authorization_endpoint:"https://bsky.social/oauth/authorize"
          ~client_id ~request_uri:"urn:ietf:params:oauth:request_uri:abc"
      in
      OUnit2.assert_bool url (String.contains url '?');
      OUnit2.assert_bool url
        (let needle = "request_uri=" in
         let rec find i =
           i + String.length needle <= String.length url
           && (String.sub url i (String.length needle) = needle || find (i + 1))
         in
         find 0)
  | Oauth.Denied _ -> OUnit2.assert_failure "expected authorized redirect"

let test_redirect_denied _ =
  match
    Oauth.parse_redirect
      "https://client.example/cb?error=access_denied&error_description=nope&state=abc"
  with
  | Oauth.Denied { error; description; state } ->
      OUnit2.assert_equal ~printer:(fun x -> x) "access_denied" error;
      OUnit2.assert_equal (Some "nope") description;
      OUnit2.assert_equal (Some "abc") state
  | Oauth.Authorized _ -> OUnit2.assert_failure "expected denied redirect"

let test_redirect_state_mismatch _ =
  OUnit2.assert_bool "state mismatch accepted"
    (try
       Oauth.expect_state ~expected:"nope"
         (Oauth.Authorized
            { code = "x"; state = "abc"; iss = Some "https://bsky.social" });
       false
     with Failure _ -> true)

let test_token_response_guards _ =
  let good =
    Oauth.parse_token_response
      (`Assoc
        [
          ("access_token", `String "tok");
          ("token_type", `String "DPoP");
          ("expires_in", `Int 300);
          ("refresh_token", `String "rt");
          ("scope", `String "atproto transition:generic");
          ("sub", `String "did:plc:7iza6de2dwap2sbkpav7c6c6");
        ])
  in
  OUnit2.assert_equal ~printer:(fun x -> x) "tok" good.access_token;
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "did:plc:7iza6de2dwap2sbkpav7c6c6" good.sub;
  let rejects json =
    try
      ignore (Oauth.parse_token_response json);
      false
    with Failure _ -> true
  in
  OUnit2.assert_bool "bearer accepted"
    (rejects
       (`Assoc
         [
           ("access_token", `String "tok");
           ("token_type", `String "Bearer");
           ("scope", `String "atproto");
           ("sub", `String "did:plc:7iza6de2dwap2sbkpav7c6c6");
         ]));
  OUnit2.assert_bool "missing atproto accepted"
    (rejects
       (`Assoc
         [
           ("access_token", `String "tok");
           ("token_type", `String "DPoP");
           ("scope", `String "transition:generic");
           ("sub", `String "did:plc:7iza6de2dwap2sbkpav7c6c6");
         ]));
  OUnit2.assert_bool "missing sub accepted"
    (rejects
       (`Assoc
         [
           ("access_token", `String "tok");
           ("token_type", `String "DPoP");
           ("scope", `String "atproto");
         ]))

let test_client_assertion _ =
  let priv, pub = p256_pair () in
  let jwt =
    Oauth.client_assertion ~priv ~pub ~client_id ~issuer:"https://bsky.social"
      ~kid:"oauth-client" ~jti:"assert-jti" ~iat:1_700_000_000L ()
  in
  let h, p, _ = Oauth.split_jwt jwt in
  let header = Yojson.Safe.from_string (Atproto.Base64url.Base64url.decode h) in
  let payload =
    Yojson.Safe.from_string (Atproto.Base64url.Base64url.decode p)
  in
  let open Yojson.Safe.Util in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "ES256"
    (header |> member "alg" |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    client_id
    (payload |> member "iss" |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "https://bsky.social"
    (payload |> member "aud" |> to_string);
  OUnit2.assert_bool "assertion verifies" (Oauth.verify_dpop ~pub jwt)

let test_dpop_nonce_claim _ =
  let priv, pub = p256_pair () in
  let proof =
    Oauth.dpop_proof ~priv ~pub ~htm:"POST" ~htu:"https://bsky.social/oauth/par"
      ~nonce:"server-nonce" ~jti:"n1" ~iat:1L ()
  in
  let claims = Oauth.parse_dpop proof in
  OUnit2.assert_equal (Some "server-nonce") claims.nonce;
  OUnit2.assert_bool "nonce proof verifies" (Oauth.verify_dpop ~pub proof)

let test_par_token_loop_retries_nonce _ =
  let priv, pub = p256_pair () in
  let par_hits = ref 0 in
  let seen_nonce = ref None in
  let http ~url ~headers ~body:_ =
    let dpop = List.assoc "DPoP" headers in
    let claims = Oauth.parse_dpop dpop in
    if url = "https://bsky.social/oauth/par" then (
      incr par_hits;
      if !par_hits = 1 then
        {
          Oauth.status = 400;
          headers = [ ("DPoP-Nonce", "server-nonce-1") ];
          body =
            {|{"error":"use_dpop_nonce","error_description":"retry with nonce"}|};
        }
      else (
        seen_nonce := claims.nonce;
        {
          Oauth.status = 201;
          headers = [ ("DPoP-Nonce", "server-nonce-2") ];
          body =
            {|{"request_uri":"urn:ietf:params:oauth:request_uri:abc","expires_in":90}|};
        }))
    else if url = "https://bsky.social/oauth/token" then
      {
        Oauth.status = 200;
        headers = [];
        body =
          {|{"access_token":"tok","token_type":"DPoP","expires_in":300,"refresh_token":"rt","scope":"atproto transition:generic","sub":"did:plc:7iza6de2dwap2sbkpav7c6c6"}|};
      }
    else failwith ("unexpected url " ^ url)
  in
  let pkce = Oauth.pkce_s256 ~verifier:rfc7636_verifier () in
  let par_form =
    Oauth.pushed_authorization_body ~client_id ~redirect_uri
      ~code_challenge:pkce.challenge ~state:"abc" ()
  in
  let par, nonce =
    Oauth.push_authorization ~http ~priv ~pub
      ~par_url:"https://bsky.social/oauth/par" ~form:par_form ()
  in
  OUnit2.assert_equal 2 !par_hits;
  OUnit2.assert_equal (Some "server-nonce-1") !seen_nonce;
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "urn:ietf:params:oauth:request_uri:abc" par.request_uri;
  OUnit2.assert_equal (Some 90) par.expires_in;
  OUnit2.assert_equal (Some "server-nonce-2") nonce;
  let token_form =
    Oauth.token_body ~client_id ~redirect_uri ~code:"authz-code"
      ~code_verifier:pkce.verifier ()
  in
  let token, _ =
    Oauth.exchange_code ~http ~priv ~pub
      ~token_url:"https://bsky.social/oauth/token" ~form:token_form ()
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "did:plc:7iza6de2dwap2sbkpav7c6c6" token.sub;
  let headers =
    Oauth.resource_request_headers ~priv ~pub ~htm:"GET"
      ~htu:"https://pds.example/xrpc/com.atproto.repo.getRecord"
      ~access_token:token.access_token ()
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "DPoP tok"
    (List.assoc "Authorization" headers)

let test_htu_strips_query_and_fragment _ =
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "https://pds.example/xrpc/com.atproto.repo.getRecord"
    (Oauth.htu_of_url
       "https://pds.example/xrpc/com.atproto.repo.getRecord?repo=did:plc:abc#frag")

let test_expect_sub_and_expires _ =
  let token =
    Oauth.parse_token_response
      (`Assoc
        [
          ("access_token", `String "tok");
          ("token_type", `String "DPoP");
          ("expires_in", `Int 300);
          ("scope", `String "atproto");
          ("sub", `String "did:plc:7iza6de2dwap2sbkpav7c6c6");
        ])
  in
  Oauth.expect_sub ~expected:"did:plc:7iza6de2dwap2sbkpav7c6c6" token;
  OUnit2.assert_bool "sub mismatch accepted"
    (try
       Oauth.expect_sub ~expected:"did:plc:aaaaaaaaaaaaaaaaaaaaaaaa" token;
       false
     with Failure _ -> true);
  match Oauth.expires_at ~issued_at:1_000. token with
  | Some at -> OUnit2.assert_equal ~printer:string_of_float 1_300. at
  | None -> OUnit2.assert_failure "expected expires_at"

let test_as_metadata_rejects_false_request_uri_registration _ =
  let bad =
    match sample_as_json with
    | `Assoc fields ->
        `Assoc (fields @ [ ("require_request_uri_registration", `Bool false) ])
    | _ -> sample_as_json
  in
  OUnit2.assert_bool "false require_request_uri_registration accepted"
    (try
       Oauth.validate_as_metadata (Oauth.parse_as_metadata bad);
       false
     with Failure _ -> true)

(* A PDS answers 401 when the nonce has gone stale (RFC 9449 §9). It names
   the error in the body, in [WWW-Authenticate], or both. *)
let test_resource_request_retries_nonce_401 _ =
  let priv, pub = p256_pair () in
  let get first =
    let nonces = ref [] in
    let http ~url:_ ~method_:_ ~headers ~body:_ =
      let claims = Oauth.parse_dpop (List.assoc "DPoP" headers) in
      nonces := claims.nonce :: !nonces;
      if claims.nonce = Some "fresh" then
        { Oauth.status = 200; headers = []; body = "{}" }
      else first
    in
    let resp, nonce =
      Oauth.request_with_dpop ~http ~priv ~pub
        ~url:"https://pds.example/xrpc/com.atproto.server.getSession" ~htm:"GET"
        ~access_token:"tok" ~nonce:"stale" ()
    in
    (resp.status, nonce, List.rev !nonces)
  in
  let fresh = ("DPoP-Nonce", "fresh") in
  let challenge error =
    ("WWW-Authenticate", Printf.sprintf {|DPoP algs="ES256", error="%s"|} error)
  in
  let retried = (200, Some "fresh", [ Some "stale"; Some "fresh" ]) in
  OUnit2.assert_equal retried
    (get
       {
         Oauth.status = 401;
         headers = [ fresh ];
         body = {|{"error":"use_dpop_nonce","message":"DPoP nonce mismatch"}|};
       });
  OUnit2.assert_equal retried
    (get
       {
         Oauth.status = 401;
         headers = [ fresh; challenge "use_dpop_nonce" ];
         body = "";
       });
  (* Any other 401 is the answer. *)
  OUnit2.assert_equal
    (401, Some "fresh", [ Some "stale" ])
    (get
       {
         Oauth.status = 401;
         headers = [ fresh; challenge "invalid_token" ];
         body = {|{"error":"InvalidToken"}|};
       })

let test_resource_request_retries_nonce _ =
  let priv, pub = p256_pair () in
  let hits = ref 0 in
  let seen_nonce = ref None in
  let http ~url:_ ~method_:_ ~headers ~body:_ =
    incr hits;
    let claims = Oauth.parse_dpop (List.assoc "DPoP" headers) in
    if !hits = 1 then
      {
        Oauth.status = 400;
        headers = [ ("DPoP-Nonce", "rs-nonce-1") ];
        body = {|{"error":"use_dpop_nonce"}|};
      }
    else (
      seen_nonce := claims.nonce;
      { Oauth.status = 200; headers = []; body = {|{"ok":true}|} })
  in
  let resp, _ =
    Oauth.request_with_dpop ~http ~priv ~pub
      ~url:"https://pds.example/xrpc/com.atproto.repo.getRecord?repo=x"
      ~htm:"GET" ~access_token:"tok" ()
  in
  OUnit2.assert_equal 2 !hits;
  OUnit2.assert_equal (Some "rs-nonce-1") !seen_nonce;
  OUnit2.assert_equal 200 resp.status

let test_use_dpop_nonce_without_header_fails _ =
  let priv, pub = p256_pair () in
  let http ~url:_ ~headers:_ ~body:_ =
    { Oauth.status = 400; headers = []; body = {|{"error":"use_dpop_nonce"}|} }
  in
  OUnit2.assert_bool "missing DPoP-Nonce accepted"
    (try
       ignore
         (Oauth.post_with_dpop ~http ~priv ~pub
            ~url:"https://bsky.social/oauth/par" ~htm:"POST" ~body:"" ());
       false
     with Failure msg ->
       let needle = "DPoP-Nonce" in
       let rec find i =
         i + String.length needle <= String.length msg
         && (String.sub msg i (String.length needle) = needle || find (i + 1))
       in
       find 0)

let test_metadata_optional_uris _ =
  let meta =
    Oauth.public_metadata ~client_id ~redirect_uris:[ redirect_uri ]
      ~logo_uri:"https://client.example/logo.png"
      ~tos_uri:"https://client.example/tos"
      ~policy_uri:"https://client.example/policy" ()
  in
  let json = Oauth.metadata_to_json meta in
  let parsed = Oauth.metadata_of_json json in
  OUnit2.assert_equal (Some "https://client.example/logo.png") parsed.logo_uri;
  OUnit2.assert_equal (Some "https://client.example/tos") parsed.tos_uri;
  OUnit2.assert_equal (Some "https://client.example/policy") parsed.policy_uri

let test_live_as_metadata _ =
  Public_live.skip_unless_public ();
  let old =
    Sys.signal Sys.sigalrm (Sys.Signal_handle (fun _ -> failwith "timeout"))
  in
  ignore (Unix.alarm 20);
  Fun.protect
    ~finally:(fun () ->
      ignore (Unix.alarm 0);
      Sys.set_signal Sys.sigalrm old)
    (fun () ->
      try
        let url = Oauth.authorization_server_url () in
        let headers =
          Atproto.Cohttp_client.Cohttp_client.create_headers_from_pairs
            [
              Atproto.Cohttp_client.Cohttp_client.application_json_setting_tuple;
            ]
        in
        let body =
          Lwt_main.run
            (Atproto.Cohttp_client.Cohttp_client.get_request_with_headers url
               headers)
        in
        let meta = Oauth.parse_as_metadata (Yojson.Safe.from_string body) in
        Oauth.validate_as_metadata meta;
        OUnit2.assert_equal
          ~printer:(fun x -> x)
          "https://bsky.social" meta.issuer
      with exn ->
        Public_live.skip_on_host_error
          "oauth authorization-server metadata skipped: " exn)

let test_xrpc_url_and_service_auth_parse _ =
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "http://localhost:2583/xrpc/com.atproto.server.getServiceAuth?aud=did%3Aweb%3Alocalhost%3A2584&lxm=app.bsky.feed.getTimeline"
    (Oauth.xrpc_url ~origin:"http://localhost:2583"
       "com.atproto.server.getServiceAuth"
       [
         ("aud", "did:web:localhost:2584"); ("lxm", "app.bsky.feed.getTimeline");
       ]);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "http://localhost:2583/xrpc/com.atproto.server.getServiceAuth"
    (Oauth.htu_of_url
       (Oauth.xrpc_url ~origin:"http://localhost:2583"
          "com.atproto.server.getServiceAuth"
          [ ("aud", "did:web:localhost:2584") ]));
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "svc-jwt"
    (Oauth.parse_service_auth_token (`Assoc [ ("token", `String "svc-jwt") ]));
  OUnit2.assert_bool "empty token accepted"
    (try
       ignore
         (Oauth.parse_service_auth_token (`Assoc [ ("token", `String "") ]));
       false
     with Failure _ -> true)

let test_get_service_auth_dpop _ =
  let priv, pub = p256_pair () in
  let hits = ref 0 in
  let seen_htu = ref "" in
  let seen_auth = ref "" in
  let http ~url ~method_ ~headers ~body:_ =
    incr hits;
    seen_htu := Oauth.htu_of_url url;
    seen_auth := List.assoc "Authorization" headers;
    let claims = Oauth.parse_dpop (List.assoc "DPoP" headers) in
    OUnit2.assert_equal ~printer:(fun x -> x) "GET" method_;
    OUnit2.assert_equal ~printer:(fun x -> x) "GET" claims.htm;
    if !hits = 1 then
      {
        Oauth.status = 400;
        headers = [ ("DPoP-Nonce", "svc-nonce-1") ];
        body = {|{"error":"use_dpop_nonce"}|};
      }
    else
      {
        Oauth.status = 200;
        headers = [ ("DPoP-Nonce", "svc-nonce-2") ];
        body = {|{"token":"appview-service-jwt"}|};
      }
  in
  let token, nonce =
    Oauth.get_service_auth ~http ~priv ~pub ~pds_origin:"http://localhost:2583"
      ~access_token:"oauth-tok" ~aud:"did:web:localhost:2584"
      ~lxm:"app.bsky.feed.getTimeline" ()
  in
  OUnit2.assert_equal 2 !hits;
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "http://localhost:2583/xrpc/com.atproto.server.getServiceAuth" !seen_htu;
  OUnit2.assert_equal ~printer:(fun x -> x) "DPoP oauth-tok" !seen_auth;
  OUnit2.assert_equal ~printer:(fun x -> x) "appview-service-jwt" token;
  OUnit2.assert_equal (Some "svc-nonce-2") nonce;
  let json, _ =
    Oauth.xrpc_get_dpop ~http ~priv ~pub ~origin:"http://localhost:2583"
      ~access_token:"oauth-tok" ~nonce:"svc-nonce-2"
      "com.atproto.server.getServiceAuth"
      [ ("aud", "did:web:localhost:2584") ]
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "appview-service-jwt"
    (Oauth.parse_service_auth_token json)

let test_xrpc_post_dpop _ =
  let priv, pub = p256_pair () in
  let hits = ref 0 in
  let seen_proxy = ref "" in
  let seen_htm = ref "" in
  let http ~url:_ ~method_ ~headers ~body =
    incr hits;
    seen_htm := method_;
    (seen_proxy :=
       match List.assoc_opt "atproto-proxy" headers with
       | Some v -> v
       | None -> "");
    OUnit2.assert_equal
      ~printer:(fun x -> x)
      "DPoP oauth-tok"
      (List.assoc "Authorization" headers);
    let claims = Oauth.parse_dpop (List.assoc "DPoP" headers) in
    OUnit2.assert_equal ~printer:(fun x -> x) "POST" claims.htm;
    OUnit2.assert_bool "POST body"
      (match body with Some b -> b <> "" | None -> false);
    if !hits = 1 then
      {
        Oauth.status = 400;
        headers = [ ("DPoP-Nonce", "post-nonce-1") ];
        body = {|{"error":"use_dpop_nonce"}|};
      }
    else
      {
        Oauth.status = 200;
        headers = [ ("DPoP-Nonce", "post-nonce-2") ];
        body = {|{"id":1}|};
      }
  in
  let json, nonce =
    Oauth.xrpc_post_dpop ~http ~priv ~pub ~origin:"http://localhost:2583"
      ~access_token:"oauth-tok"
      ~extra:
        [
          ("atproto-proxy", "did:plc:mod000111222333444555666#atproto_labeler");
        ]
      "tools.ozone.moderation.emitEvent" {|{"event":{}}|}
  in
  OUnit2.assert_equal 2 !hits;
  OUnit2.assert_equal ~printer:(fun x -> x) "POST" !seen_htm;
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "did:plc:mod000111222333444555666#atproto_labeler" !seen_proxy;
  OUnit2.assert_equal (Some "post-nonce-2") nonce;
  OUnit2.assert_equal ~printer:string_of_int 1
    (Yojson.Safe.Util.to_int (Yojson.Safe.Util.member "id" json))

let test_par_prompt_and_dpop_jkt _ =
  let priv, pub = p256_pair () in
  let jkt = Oauth.dpop_jkt pub in
  OUnit2.assert_bool "dpop_jkt is base64url" (String.length jkt >= 32);
  let again = Oauth.jwk_thumbprint (Oauth.p256_jwk pub) in
  OUnit2.assert_equal ~printer:(fun x -> x) jkt again;
  let par =
    Oauth.pushed_authorization_body ~client_id ~redirect_uri
      ~code_challenge:rfc7636_challenge ~state:"s" ~prompt:"create"
      ~dpop_jkt:jkt ()
  in
  OUnit2.assert_equal (Some "create") (List.assoc_opt "prompt" par);
  OUnit2.assert_equal (Some jkt) (List.assoc_opt "dpop_jkt" par);
  ignore priv

let test_revoke_body_and_loop _ =
  let priv, pub = p256_pair () in
  let form =
    Oauth.revoke_body ~client_id ~token:"access-token"
      ~token_type_hint:"access_token" ()
  in
  OUnit2.assert_equal (Some "access-token") (List.assoc_opt "token" form);
  OUnit2.assert_equal (Some "access_token")
    (List.assoc_opt "token_type_hint" form);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "https://bsky.social/oauth/revoke" (Oauth.revocation_url ());
  let with_revocation =
    match sample_as_json with
    | `Assoc fields ->
        `Assoc
          (("revocation_endpoint", `String "https://bsky.social/oauth/revoke")
          :: fields)
    | other -> other
  in
  let as_ = Oauth.parse_as_metadata with_revocation in
  OUnit2.assert_equal (Some "https://bsky.social/oauth/revoke")
    as_.revocation_endpoint;
  let calls = ref 0 in
  let http ~url ~headers ~body =
    incr calls;
    ignore url;
    ignore headers;
    ignore body;
    { Oauth.status = 200; headers = []; body = "" }
  in
  let (), _nonce =
    Oauth.revoke ~http ~priv ~pub ~revoke_url:(Oauth.revocation_url ()) ~form ()
  in
  OUnit2.assert_equal 1 !calls

let test_provider_html_and_browser_headers _ =
  let headers = Oauth.browser_navigation_headers () in
  OUnit2.assert_equal (Some "navigate")
    (List.assoc_opt "sec-fetch-mode" headers);
  OUnit2.assert_equal (Some "document")
    (List.assoc_opt "sec-fetch-dest" headers);
  OUnit2.assert_equal (Some "none") (List.assoc_opt "sec-fetch-site" headers);
  OUnit2.assert_bool "no Origin on first navigation"
    (not (List.mem_assoc "Origin" headers));
  let err_html =
    {|<!doctype html><html><head><link rel="stylesheet" href="/@atproto/oauth-provider/~assets/client.css" /></head><body><script>window["__errorData"]=JSON.parse("{\"error\":\"invalid_request\",\"error_description\":\"Missing sec-fetch-mode header\"}");</script></body></html>|}
  in
  (match Oauth.parse_provider_html err_html with
  | Oauth.Provider_error { error; description } ->
      OUnit2.assert_equal ~printer:(fun x -> x) "invalid_request" error;
      OUnit2.assert_equal (Some "Missing sec-fetch-mode header") description;
      OUnit2.assert_bool "browser navigation error"
        (Oauth.is_browser_navigation_error error description)
  | _ -> OUnit2.assert_failure "expected Provider_error");
  let page_html =
    {|<!doctype html><html><script>window["__authorizeData"]=JSON.parse("{\"requestUri\":\"urn:ietf:params:oauth:request_uri:x\",\"clientId\":\"http://localhost\"}");</script></html>|}
  in
  (match Oauth.parse_provider_html page_html with
  | Oauth.Provider_authorize_page -> ()
  | _ -> OUnit2.assert_failure "expected Provider_authorize_page");
  OUnit2.assert_equal Oauth.Not_html
    (Oauth.parse_provider_html {|{"error":"nope"}|})

let fails_with needle f =
  try
    f ();
    false
  with Failure msg ->
    let rec find i =
      i + String.length needle <= String.length msg
      && (String.sub msg i (String.length needle) = needle || find (i + 1))
    in
    find 0

let test_https_client_id_helpers _ =
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "https://client.example/oauth-client-metadata.json"
    (Oauth.https_client_id ~host:"client.example" ());
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "https://app.example.com/client-metadata.json"
    (Oauth.https_client_id ~host:"app.example.com" ~path:"/client-metadata.json"
       ());
  OUnit2.assert_bool "port in host accepted"
    (fails_with "port" (fun () ->
         ignore (Oauth.https_client_id ~host:"client.example:8443" ())));
  OUnit2.assert_bool "https client_id"
    (Oauth.is_https_client_id "https://client.example/client-metadata.json");
  OUnit2.assert_bool "https with port"
    (not (Oauth.is_https_client_id "https://client.example:8443/meta.json"));
  OUnit2.assert_bool "https with query"
    (not
       (Oauth.is_https_client_id
          "https://client.example/client-metadata.json?x=1"));
  OUnit2.assert_bool "http public"
    (not
       (Oauth.is_https_client_id "http://client.example/client-metadata.json"));
  OUnit2.assert_bool "loopback http uri"
    (Oauth.is_loopback_http_uri "http://127.0.0.1:9/client-metadata.json");
  OUnit2.assert_bool "loopback ip redirect"
    (Oauth.is_loopback_http_redirect "http://127.0.0.1:8080/cb");
  OUnit2.assert_bool "localhost hostname redirect"
    (not (Oauth.is_loopback_http_redirect "http://localhost:8080/cb"))

let test_https_metadata_public _ =
  let client_id = Oauth.https_client_id ~host:"client.example" () in
  let meta =
    Oauth.public_https_metadata ~client_id
      ~redirect_uris:[ "https://client.example/cb" ]
      ~client_name:"Example" ()
  in
  Oauth.validate_https_metadata meta;
  OUnit2.assert_equal ~printer:(fun x -> x) client_id meta.client_id;
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "application/json" Oauth.metadata_content_type;
  let served = Oauth.metadata_http_response ~pretty:true meta in
  OUnit2.assert_equal 200 served.status;
  OUnit2.assert_equal (Some "application/json")
    (List.assoc_opt "Content-Type" served.headers);
  let parsed = Oauth.metadata_of_json (Yojson.Safe.from_string served.body) in
  OUnit2.assert_equal ~printer:(fun x -> x) client_id parsed.client_id;
  Oauth.expect_declared_redirect meta "https://client.example/cb";
  Oauth.expect_declared_scope meta ~requested:"atproto";
  OUnit2.assert_bool "undeclared redirect accepted"
    (fails_with "redirect_uri" (fun () ->
         Oauth.expect_declared_redirect meta "https://evil.example/cb"));
  OUnit2.assert_bool "undeclared scope accepted"
    (fails_with "scope" (fun () ->
         Oauth.expect_declared_scope meta ~requested:"atproto transition:email"))

let test_https_metadata_rejects_shapes _ =
  OUnit2.assert_bool "public http client_id accepted"
    (fails_with "https" (fun () ->
         Oauth.validate_metadata
           (Oauth.public_metadata
              ~client_id:"http://client.example/client-metadata.json"
              ~redirect_uris:[ "https://client.example/cb" ]
              ())));
  OUnit2.assert_bool "client_id port accepted"
    (fails_with "port" (fun () ->
         Oauth.validate_https_client_id
           "https://client.example:8443/client-metadata.json"));
  OUnit2.assert_bool "web http redirect accepted"
    (fails_with "https" (fun () ->
         Oauth.validate_metadata
           (Oauth.public_metadata
              ~client_id:"https://client.example/client-metadata.json"
              ~redirect_uris:[ "http://client.example/cb" ]
              ())));
  OUnit2.assert_bool "cross-origin https redirect accepted"
    (fails_with "origin" (fun () ->
         Oauth.validate_metadata
           (Oauth.public_metadata
              ~client_id:"https://client.example/client-metadata.json"
              ~redirect_uris:[ "https://other.example/cb" ]
              ())));
  OUnit2.assert_bool "default https port accepted"
    (fails_with "default" (fun () ->
         Oauth.validate_metadata
           (Oauth.public_metadata
              ~client_id:"https://client.example/client-metadata.json"
              ~redirect_uris:[ "https://client.example:443/cb" ]
              ())));
  OUnit2.assert_bool "http logo_uri accepted"
    (fails_with "logo_uri" (fun () ->
         Oauth.validate_metadata
           (Oauth.public_metadata
              ~client_id:"https://client.example/client-metadata.json"
              ~redirect_uris:[ "https://client.example/cb" ]
              ~logo_uri:"http://client.example/logo.png" ())));
  OUnit2.assert_bool "client_uri host mismatch accepted"
    (fails_with "hostname" (fun () ->
         Oauth.validate_metadata
           (Oauth.public_metadata
              ~client_id:"https://client.example/client-metadata.json"
              ~redirect_uris:[ "https://client.example/cb" ]
              ~client_uri:"https://other.example/" ())));
  let loopback_hosted =
    Oauth.public_metadata ~client_id:"http://127.0.0.1:9/client-metadata.json"
      ~redirect_uris:[ "http://127.0.0.1:9/cb" ]
      ~application_type:"native" ()
  in
  Oauth.validate_metadata loopback_hosted;
  OUnit2.assert_bool "loopback hosted passed https validator"
    (fails_with "https" (fun () ->
         Oauth.validate_https_metadata loopback_hosted))

let test_https_native_redirects _ =
  let client_id = "https://app.example.com/oauth-client-metadata.json" in
  let loopback =
    Oauth.public_https_metadata ~client_id ~application_type:"native"
      ~redirect_uris:[ "http://127.0.0.1:8080/cb" ]
      ()
  in
  Oauth.validate_https_metadata loopback;
  let custom =
    Oauth.public_https_metadata ~client_id ~application_type:"native"
      ~redirect_uris:[ "com.example.app:/callback" ]
      ()
  in
  Oauth.validate_https_metadata custom;
  OUnit2.assert_bool "localhost hostname native redirect accepted"
    (fails_with "redirect_uri" (fun () ->
         ignore
           (Oauth.public_https_metadata ~client_id ~application_type:"native"
              ~redirect_uris:[ "http://localhost:8080/cb" ]
              ())));
  OUnit2.assert_bool "wrong custom scheme accepted"
    (fails_with "redirect_uri" (fun () ->
         ignore
           (Oauth.public_https_metadata ~client_id ~application_type:"native"
              ~redirect_uris:[ "com.other.app:/callback" ]
              ())))

let test_fetch_client_metadata _ =
  let client_id = "https://client.example/oauth-client-metadata.json" in
  let meta =
    Oauth.public_https_metadata ~client_id
      ~redirect_uris:[ "https://client.example/cb" ]
      ()
  in
  let served = Oauth.metadata_http_response meta in
  let http ~url ~headers:_ =
    if url = client_id then served
    else { Oauth.status = 404; headers = []; body = "missing" }
  in
  let fetched = Oauth.fetch_client_metadata ~http ~client_id () in
  OUnit2.assert_equal ~printer:(fun x -> x) client_id fetched.client_id;
  let mismatch =
    {
      served with
      body =
        Oauth.metadata_document
          {
            meta with
            client_id = "https://other.example/oauth-client-metadata.json";
          };
    }
  in
  let http_mismatch ~url:_ ~headers:_ = mismatch in
  OUnit2.assert_bool "mismatched client_id accepted"
    (fails_with "exactly match" (fun () ->
         ignore (Oauth.fetch_client_metadata ~http:http_mismatch ~client_id ())));
  let http_201 ~url:_ ~headers:_ = { served with status = 201 } in
  OUnit2.assert_bool "HTTP 201 accepted"
    (fails_with "must be 200" (fun () ->
         ignore (Oauth.fetch_client_metadata ~http:http_201 ~client_id ())));
  let http_no_ct ~url:_ ~headers:_ = { served with headers = [] } in
  OUnit2.assert_bool "missing Content-Type accepted"
    (fails_with "Content-Type" (fun () ->
         ignore (Oauth.fetch_client_metadata ~http:http_no_ct ~client_id ())))

let test_start_complete_browser_login _ =
  let priv, pub = p256_pair () in
  let client_id = "https://client.example/oauth-client-metadata.json" in
  let redirect_uri = "https://client.example/cb" in
  let http_get ~url ~headers:_ =
    if
      Oauth.starts_with url
        "https://bsky.social/.well-known/oauth-protected-resource"
    then
      {
        Oauth.status = 200;
        headers = [ ("Content-Type", "application/json") ];
        body =
          Yojson.Safe.to_string
            (`Assoc
              [
                ( "authorization_servers",
                  `List [ `String "https://bsky.social" ] );
              ]);
      }
    else if
      Oauth.starts_with url
        "https://bsky.social/.well-known/oauth-authorization-server"
    then
      {
        Oauth.status = 200;
        headers = [ ("Content-Type", "application/json") ];
        body = Yojson.Safe.to_string sample_as_json;
      }
    else failwith ("unexpected GET " ^ url)
  in
  let http_post ~url ~headers:_ ~body:_ =
    if Oauth.starts_with url "https://bsky.social/oauth/par" then
      {
        Oauth.status = 201;
        headers = [ ("Content-Type", "application/json") ];
        body =
          {|{"request_uri":"urn:ietf:params:oauth:request_uri:demo","expires_in":60}|};
      }
    else if Oauth.starts_with url "https://bsky.social/oauth/token" then
      {
        Oauth.status = 200;
        headers = [ ("Content-Type", "application/json") ];
        body =
          {|{"access_token":"tok","token_type":"DPoP","scope":"atproto transition:generic","sub":"did:plc:abc123xyz0001112223333"}|};
      }
    else failwith ("unexpected POST " ^ url)
  in
  let login =
    Oauth.start_browser_login ~http_get ~http_post ~priv ~pub
      ~pds_origin:"https://bsky.social" ~client_id ~redirect_uri ()
  in
  OUnit2.assert_equal ~printer:(fun x -> x) client_id login.client_id;
  OUnit2.assert_equal ~printer:(fun x -> x) redirect_uri login.redirect_uri;
  OUnit2.assert_equal ~printer:(fun x -> x) "https://bsky.social" login.issuer;
  OUnit2.assert_bool "authorize URL"
    (Oauth.starts_with login.authorize_url
       "https://bsky.social/oauth/authorize?");
  OUnit2.assert_bool "request_uri"
    (let needle = "request_uri=" in
     let rec find i =
       i + String.length needle <= String.length login.authorize_url
       && (String.sub login.authorize_url i (String.length needle) = needle
          || find (i + 1))
     in
     find 0);
  let redirect =
    Printf.sprintf "%s?code=splendid&state=%s&iss=https%%3A%%2F%%2Fbsky.social"
      redirect_uri login.state
  in
  let token, _ =
    Oauth.complete_browser_login ~http:http_post ~priv ~pub ~login ~redirect ()
  in
  OUnit2.assert_equal ~printer:(fun x -> x) "tok" token.access_token;
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "did:plc:abc123xyz0001112223333" token.sub;
  OUnit2.assert_bool "public http start accepted"
    (fails_with "https" (fun () ->
         ignore
           (Oauth.start_browser_login ~http_get ~http_post ~priv ~pub
              ~pds_origin:"https://bsky.social"
              ~client_id:"http://client.example/client-metadata.json"
              ~redirect_uri ())))

let test_provider_api_and_cookies _ =
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "http://localhost:2583/@atproto/oauth-provider/~api/sign-in"
    (Oauth.provider_api_url ~issuer:"http://localhost:2583" "/sign-in");
  OUnit2.assert_equal ~printer:(fun x -> x) "csrf-token" Oauth.csrf_cookie_name;
  OUnit2.assert_equal ~printer:(fun x -> x) "dev-id" Oauth.device_id_cookie_name;
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "ses-id" Oauth.session_id_cookie_name;
  let cookies =
    [
      (Oauth.csrf_cookie_name, "aabbccddeeff001122334455");
      (Oauth.device_id_cookie_name, "dev1");
      (Oauth.session_id_cookie_name, "ses1");
    ]
  in
  Oauth.require_provider_cookies cookies;
  OUnit2.assert_bool "missing csrf accepted"
    (try
       Oauth.require_provider_cookies
         [
           (Oauth.device_id_cookie_name, "dev1");
           (Oauth.session_id_cookie_name, "ses1");
         ];
       false
     with Failure _ -> true);
  let headers =
    Oauth.provider_same_origin_headers ~issuer:"http://localhost:2583"
      ~referer:"http://localhost:2583/oauth/authorize?request_uri=urn:x"
      ~cookies ()
  in
  OUnit2.assert_equal (Some "same-origin")
    (List.assoc_opt "sec-fetch-mode" headers);
  OUnit2.assert_equal (Some "aabbccddeeff001122334455")
    (List.assoc_opt Oauth.csrf_header_name headers);
  OUnit2.assert_bool "cookie header has csrf"
    (let c = List.assoc "Cookie" headers in
     let needle = "csrf-token=aabbccddeeff001122334455" in
     let rec find i =
       i + String.length needle <= String.length c
       && (String.sub c i (String.length needle) = needle || find (i + 1))
     in
     find 0);
  let signin =
    Oauth.sign_in_body ~identifier:"alice.test" ~password:"hunter2" ()
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "alice.test"
    (Yojson.Safe.Util.to_string (Yojson.Safe.Util.member "identifier" signin));
  let did, ephemeral =
    Oauth.parse_sign_in_response
      (`Assoc
        [
          ( "account",
            `Assoc
              [
                ("did", `String "did:plc:7iza6de2dwap2sbkpav7c6c6");
                ("handle", `String "alice.test");
              ] );
        ])
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "did:plc:7iza6de2dwap2sbkpav7c6c6" did;
  OUnit2.assert_equal None ephemeral;
  let consent = Oauth.consent_body ~did () in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    did
    (Yojson.Safe.Util.to_string (Yojson.Safe.Util.member "did" consent));
  match
    Oauth.parse_consent_response
      (`Assoc
        [
          ( "url",
            `String
              "http://localhost:2583/oauth/authorize/redirect?redirect_mode=query&redirect_uri=http%3A%2F%2F127.0.0.1%3A9%2Fcb&iss=http%3A%2F%2Flocalhost%3A2583&state=abc&code=cod-1"
          );
        ])
  with
  | Oauth.Authorized { code; state; iss } ->
      OUnit2.assert_equal ~printer:(fun x -> x) "cod-1" code;
      OUnit2.assert_equal ~printer:(fun x -> x) "abc" state;
      OUnit2.assert_equal (Some "http://localhost:2583") iss
  | Oauth.Denied _ -> OUnit2.assert_failure "expected authorized consent url"

let suite =
  "oauth"
  >::: [
         "test_pkce_rfc7636" >:: test_pkce_rfc7636;
         "test_pkce_rejects_short_verifier" >:: test_pkce_rejects_short_verifier;
         "test_pkce_s256_roundtrip" >:: test_pkce_s256_roundtrip;
         "test_generate_dpop_pair" >:: test_generate_dpop_pair;
         "test_dpop_sign_and_verify" >:: test_dpop_sign_and_verify;
         "test_dpop_ath" >:: test_dpop_ath;
         "test_par_and_token_shapes" >:: test_par_and_token_shapes;
         "test_client_metadata_public" >:: test_client_metadata_public;
         "test_client_metadata_confidential"
         >:: test_client_metadata_confidential;
         "test_client_metadata_rejects_private_jwk"
         >:: test_client_metadata_rejects_private_jwk;
         "test_localhost_client_metadata" >:: test_localhost_client_metadata;
         "test_origin_aware_oauth_urls" >:: test_origin_aware_oauth_urls;
         "test_loopback_http_issuer_validates"
         >:: test_loopback_http_issuer_validates;
         "test_public_http_issuer_rejected" >:: test_public_http_issuer_rejected;
         "test_as_and_resource_metadata" >:: test_as_and_resource_metadata;
         "test_as_metadata_rejects_missing_par"
         >:: test_as_metadata_rejects_missing_par;
         "test_redirect_and_authorize_url" >:: test_redirect_and_authorize_url;
         "test_redirect_denied" >:: test_redirect_denied;
         "test_redirect_state_mismatch" >:: test_redirect_state_mismatch;
         "test_token_response_guards" >:: test_token_response_guards;
         "test_client_assertion" >:: test_client_assertion;
         "test_dpop_nonce_claim" >:: test_dpop_nonce_claim;
         "test_par_token_loop_retries_nonce"
         >:: test_par_token_loop_retries_nonce;
         "test_htu_strips_query_and_fragment"
         >:: test_htu_strips_query_and_fragment;
         "test_expect_sub_and_expires" >:: test_expect_sub_and_expires;
         "test_as_metadata_rejects_false_request_uri_registration"
         >:: test_as_metadata_rejects_false_request_uri_registration;
         "test_resource_request_retries_nonce_401"
         >:: test_resource_request_retries_nonce_401;
         "test_resource_request_retries_nonce"
         >:: test_resource_request_retries_nonce;
         "test_use_dpop_nonce_without_header_fails"
         >:: test_use_dpop_nonce_without_header_fails;
         "test_metadata_optional_uris" >:: test_metadata_optional_uris;
         "test_live_as_metadata" >:: test_live_as_metadata;
         "test_xrpc_url_and_service_auth_parse"
         >:: test_xrpc_url_and_service_auth_parse;
         "test_get_service_auth_dpop" >:: test_get_service_auth_dpop;
         "test_xrpc_post_dpop" >:: test_xrpc_post_dpop;
         "test_par_prompt_and_dpop_jkt" >:: test_par_prompt_and_dpop_jkt;
         "test_revoke_body_and_loop" >:: test_revoke_body_and_loop;
         "test_provider_html_and_browser_headers"
         >:: test_provider_html_and_browser_headers;
         "test_provider_api_and_cookies" >:: test_provider_api_and_cookies;
         "test_https_client_id_helpers" >:: test_https_client_id_helpers;
         "test_https_metadata_public" >:: test_https_metadata_public;
         "test_https_metadata_rejects_shapes"
         >:: test_https_metadata_rejects_shapes;
         "test_https_native_redirects" >:: test_https_native_redirects;
         "test_fetch_client_metadata" >:: test_fetch_client_metadata;
         "test_start_complete_browser_login"
         >:: test_start_complete_browser_login;
       ]

let () = run_test_tt_main suite
