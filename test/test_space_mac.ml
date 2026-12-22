open OUnit2
open Atproto.Space_mac
open Atproto.Space_commit
open Atproto.Cid
open Atproto.Hash
open Atproto.Did_key
open Atproto.Base64url

(* Vectors from bluesky-social/atproto#6031 packages/space/src/kem.test.ts
   and mac.test.ts. *)

let pp x = x
let key_share = "did:key:zDnaExample"
let space = "at:space/did:example:space/app.bsky.group/test"
let uri = space ^ "/did:example:alice/app.bsky.feed.post/1"

let cid_a =
  Cid.of_string "bafyreidefdycgbfy3oglcb6ism3eqhyp5llsrpzxjsuac2gsy4mtrtx244"

let commit =
  {
    Space_commit.ver = 1;
    space;
    repo = "did:example:alice";
    rev = "3kbcq3p7ad400";
    data = String.make 32 '\x01';
  }

let commit_request = Space_mac.format_request Commit ~key_share

let commit_params =
  String.sub commit_request 4 (String.length commit_request - 4)

let secret = String.init 32 (fun i -> Char.chr (i * 7 land 0xff))
let hmac base = Digestif.SHA256.(to_raw_string (hmac_string ~key:secret base))
let b64 = Base64url.encode_std ~pad:true

(* HPKE export-only DHKEM(P-256, HKDF-SHA256): enc / skRm from the CFRG
   test vectors; secret computed with Go crypto/hpke, info "atproto-mac". *)
let test_kem_vector _ =
  let enc =
    Hash.hex_decode
      "04d804370b7e24b94749eb1dc8df6d4d4a5d75f9effad01739ebcad5c54a40d57aaa8b4190fc124dbde2e4f1e1d1b012a3bc4038157dc29b55533a932306d8d38d"
  in
  let sk_rm =
    Hash.hex_decode
      "62c3868357a464f8461d03aa0182c7cebcde841036aea7230ddc7339f1088346"
  in
  let expected =
    "2060e0558d1b34c10086bc137f849bb79ba59fcdc30544418e35c9cd301f0d0d"
  in
  let kp = Space_mac.kem_keypair_of_octets sk_rm in
  let enc_did =
    match Mirage_crypto_ec.P256.Dsa.pub_of_octets enc with
    | Ok pub ->
        Did_key.to_string
          (Did_key.of_p256_octets
             (Mirage_crypto_ec.P256.Dsa.pub_to_octets ~compress:true pub))
    | Error _ -> assert_failure "bad enc"
  in
  assert_equal ~printer:pp expected
    (Hash.hex_encode (Space_mac.decapsulate kp ~key_share:enc_did))

let test_kem_roundtrip _ =
  let author = Space_mac.kem_keypair_generate () in
  let author_did = Space_mac.kem_key_did author in
  assert_bool "did:key:zDn" (String.sub author_did 0 11 = "did:key:zDn");
  let a = Space_mac.encapsulate author_did in
  let b = Space_mac.encapsulate author_did in
  assert_equal 32 (String.length a.shared_secret);
  assert_equal ~printer:Hash.hex_encode a.shared_secret
    (Space_mac.decapsulate author ~key_share:a.key_share);
  assert_bool "fresh key share" (a.key_share <> b.key_share);
  let other = Space_mac.kem_keypair_generate () in
  assert_bool "other author"
    (Space_mac.decapsulate other ~key_share:a.key_share <> a.shared_secret)

let test_kem_rejects _ =
  let k256 = "did:key:zQ3shokFTS3brHcDQrn82RUDfCZESWL1ZdCEJwekUDPQiYBme" in
  assert_raises (Space_mac.Kem_error "KEM key must be a P-256 did:key")
    (fun () -> Space_mac.encapsulate k256);
  let author = Space_mac.kem_keypair_generate () in
  assert_bool "unparseable"
    (match Space_mac.decapsulate author ~key_share:"did:key:nope" with
    | _ -> false
    | exception Space_mac.Kem_error _ -> true);
  (* The same point, but not in the one form a did:key takes. *)
  let _, pub = Mirage_crypto_ec.P256.Dsa.generate () in
  let share compress =
    Did_key.to_string
      (Did_key.of_p256_octets
         (Mirage_crypto_ec.P256.Dsa.pub_to_octets ~compress pub))
  in
  let good = share true in
  ignore (Space_mac.decapsulate author ~key_share:good);
  assert_raises (Space_mac.Kem_error "invalid KEM key") (fun () ->
      Space_mac.decapsulate author ~key_share:(share false));
  let capital = "did:key:Z" ^ String.sub good 9 (String.length good - 9) in
  assert_bool "capital Z"
    (match Space_mac.decapsulate author ~key_share:capital with
    | _ -> false
    | exception Space_mac.Kem_error _ -> true)

let test_hkdf_rfc5869 _ =
  (* RFC 5869 A.1 *)
  let ikm = String.make 22 '\x0b' in
  let salt = Hash.hex_decode "000102030405060708090a0b0c" in
  let info = Hash.hex_decode "f0f1f2f3f4f5f6f7f8f9" in
  let prk = Space_mac.hkdf_extract ~salt ikm in
  assert_equal ~printer:pp
    "077709362c2e32df0ddc3f0dc47bba6390b6c73bb50f9c3122ec844ad7c2b3e5"
    (Hash.hex_encode prk);
  assert_equal ~printer:pp
    "3cb25f25faacd57a90434f64d0362f2a2d2d0a90cf1a5a4c5db02d56ecc4c5bf34007208d5b887185865"
    (Hash.hex_encode (Space_mac.hkdf_expand ~prk ~info 42))

let test_format_request _ =
  assert_equal ~printer:pp
    "mac=(\"atproto-space-commit\";sf);keyid=\"did:key:zDnaExample\";tag=\"atproto-space-commit\""
    commit_request;
  assert_equal ~printer:pp
    "mac=(\"atproto-space-record\";sf);keyid=\"did:key:zDnaExample\";tag=\"atproto-space-record\""
    (Space_mac.format_request Record ~key_share)

let test_parse_request _ =
  (match Space_mac.parse_request Commit (Some commit_request) with
  | Some r ->
      assert_equal ~printer:pp "mac" r.label;
      assert_equal ~printer:pp key_share r.key_share;
      assert_equal ~printer:pp commit_params r.signature_params
  | None -> assert_failure "expected a request");
  (match
     Space_mac.parse_request Commit
       (Some ("other=(\"content-digest\");tag=\"other\", m=" ^ commit_params))
   with
  | Some r -> assert_equal ~printer:pp "m" r.label
  | None -> assert_failure "expected a request under label m");
  assert_equal None (Space_mac.parse_request Commit None);
  assert_equal None
    (Space_mac.parse_request Commit
       (Some (Space_mac.format_request Record ~key_share)));
  assert_bool "explicit alg"
    (Space_mac.parse_request Commit
       (Some (commit_request ^ ";alg=\"hmac-sha256\""))
    <> None);
  List.iter
    (fun (header, msg) ->
      assert_raises (Space_mac.Mac_error msg) (fun () ->
          Space_mac.parse_request Commit (Some header)))
    [
      ( "mac=(\"atproto-space-commit\";sf);keyid=\"key-1\";tag=\"atproto-space-commit\"",
        "missing or malformed keyid" );
      ( commit_request ^ ";alg=\"hmac-sha512\"",
        "MAC algorithm must be hmac-sha256" );
      (commit_request ^ ";nonce=\"x\"", "unsupported MAC parameter: nonce");
      ( "mac=(\"atproto-space-commit\");keyid=\"did:key:zDnaExample\";tag=\"atproto-space-commit\"",
        "MAC must cover exactly (\"atproto-space-commit\";sf)" );
    ]

let test_commit_header _ =
  let covered =
    "ver=1, repo=\"did:example:alice\", space=\"" ^ space
    ^ "\", rev=\"3kbcq3p7ad400\", \
       data=:AQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQE=:"
  in
  assert_equal ~printer:pp covered (Space_mac.commit_header commit);
  let request =
    Option.get (Space_mac.parse_request Commit (Some ("sig1=" ^ commit_params)))
  in
  let headers =
    Space_mac.create_commit_headers commit request ~shared_secret:secret
  in
  let base =
    "\"atproto-space-commit\";sf: " ^ covered ^ "\n\"@signature-params\": "
    ^ commit_params
  in
  assert_equal
    [
      ("atproto-space-commit", covered);
      ("signature-input", "sig1=" ^ commit_params);
      ("signature", "sig1=:" ^ b64 (hmac base) ^ ":");
    ]
    headers

let enc = { Space_mac.key_share; shared_secret = secret }

let commit_mac ?(shared_secret = secret) () =
  let request =
    Option.get (Space_mac.parse_request Commit (Some commit_request))
  in
  Space_mac.create_commit_headers commit request ~shared_secret

let test_verify_commit _ =
  let repo = commit.repo in
  Space_mac.verify_commit ~space ~repo enc (commit_mac ()) commit;
  assert_raises (Space_mac.Mac_error "MAC does not match") (fun () ->
      Space_mac.verify_commit ~space ~repo enc
        (commit_mac ~shared_secret:(String.make 32 'x') ())
        commit);
  assert_raises (Space_mac.Mac_error "commit does not match its MAC") (fun () ->
      Space_mac.verify_commit ~space ~repo enc (commit_mac ())
        { commit with rev = "3kbcq3p7ad401" });
  assert_raises
    (Space_commit.Invalid "commit is for another repo: did:example:alice")
    (fun () ->
      Space_mac.verify_commit ~space ~repo:"did:example:bob" enc (commit_mac ())
        commit);
  assert_raises (Space_mac.Mac_error "missing or malformed signature headers")
    (fun () -> Space_mac.verify_commit ~space ~repo enc [] commit);
  (* keyid must be the key share the request used *)
  assert_raises
    (Space_mac.Mac_error "signature keyid does not match the expected key")
    (fun () ->
      Space_mac.verify_commit ~space ~repo
        { enc with key_share = "did:key:zDnaOther" }
        (commit_mac ()) commit)

(* A host that is not this library may choose other parameters and
   labels; the MAC is found by tag and checked over what was sent. *)
let test_verify_commit_other_params _ =
  let params =
    "(\"atproto-space-commit\";sf);keyid=\"did:key:zDnaExample\";tag=\"atproto-space-commit\";created=1700000000"
  in
  let covered = Space_mac.commit_header commit in
  let headers =
    [
      ("Atproto-Space-Commit", covered);
      ("Signature-Input", "x=" ^ params);
      ( "Signature",
        "x=:"
        ^ b64
            (hmac
               ("\"atproto-space-commit\";sf: " ^ covered
              ^ "\n\"@signature-params\": " ^ params))
        ^ ":" );
    ]
  in
  Space_mac.verify_commit ~space ~repo:commit.repo enc headers commit

(* The covered header is MACed as received: an unpadded byte sequence
   keeps its text (as the reference [structured-headers] does), and
   signature fields split over several lines (e.g. an intermediary's own
   signature) are combined, as fetch's [Headers.get] does. *)
let test_verify_commit_as_received _ =
  let params =
    "(\"atproto-space-commit\";sf);keyid=\"did:key:zDnaExample\";tag=\"atproto-space-commit\""
  in
  let covered =
    "ver=1, repo=\"did:example:alice\", space=\"" ^ space
    ^ "\", rev=\"3kbcq3p7ad400\", \
       data=:AQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQE:"
  in
  let mac =
    hmac
      ("\"atproto-space-commit\";sf: " ^ covered ^ "\n\"@signature-params\": "
     ^ params)
  in
  let headers =
    [
      ("Atproto-Space-Commit", covered);
      ("Signature-Input", "proxy=(\"@method\");tag=\"other\"");
      ("Signature-Input", "m=" ^ params);
      ("Signature", "proxy=:AAAA:");
      ("Signature", "m=:" ^ b64 mac ^ ":");
    ]
  in
  Space_mac.verify_commit ~space ~repo:commit.repo enc headers commit;
  assert_equal (Some "a, b")
    (Space_mac.header [ ("X-A", "a"); ("x-a", "b"); ("y", "c") ] "x-a")

let test_record_mac _ =
  let request =
    Option.get
      (Space_mac.parse_request Record
         (Some (Space_mac.format_request Record ~key_share)))
  in
  let headers =
    Space_mac.create_record_headers ~uri ~cid:cid_a request
      ~shared_secret:secret
  in
  assert_equal ~printer:pp
    ("uri=\"" ^ uri ^ "\", cid=\"" ^ Cid.to_string cid_a ^ "\"")
    (List.assoc "atproto-space-record" headers);
  let value = `Assoc [ ("text", `String "hello") ] in
  let cid = Cid.to_string cid_a in
  Space_mac.verify_record ~uri enc headers ~response_uri:uri ~cid ~value;
  assert_raises (Space_commit.Invalid "record value does not match its cid")
    (fun () ->
      Space_mac.verify_record ~uri enc headers ~response_uri:uri ~cid
        ~value:(`Assoc [ ("text", `String "world") ]));
  assert_raises
    (Space_commit.Invalid ("record is not the one requested: " ^ space ^ "/x"))
    (fun () ->
      Space_mac.verify_record ~uri enc headers ~response_uri:(space ^ "/x") ~cid
        ~value);
  let other_uri = space ^ "/did:example:alice/app.bsky.feed.post/2" in
  assert_raises (Space_mac.Mac_error "record does not match its MAC") (fun () ->
      Space_mac.verify_record ~uri:other_uri enc headers ~response_uri:other_uri
        ~cid ~value)

(* End to end with real keys: syncer encapsulates, host decapsulates. *)
let test_end_to_end _ =
  let author = Space_mac.kem_keypair_generate () in
  let enc = Space_mac.encapsulate (Space_mac.kem_key_did author) in
  let request_header =
    Space_mac.format_request Commit ~key_share:enc.key_share
  in
  let request =
    Option.get (Space_mac.parse_request Commit (Some request_header))
  in
  let host_secret = Space_mac.decapsulate author ~key_share:request.key_share in
  let headers =
    Space_mac.create_commit_headers commit request ~shared_secret:host_secret
  in
  Space_mac.verify_commit ~space ~repo:commit.repo enc headers commit

let suite =
  "space_mac"
  >::: [
         "test_kem_vector" >:: test_kem_vector;
         "test_verify_commit_as_received" >:: test_verify_commit_as_received;
         "test_kem_roundtrip" >:: test_kem_roundtrip;
         "test_kem_rejects" >:: test_kem_rejects;
         "test_hkdf_rfc5869" >:: test_hkdf_rfc5869;
         "test_format_request" >:: test_format_request;
         "test_parse_request" >:: test_parse_request;
         "test_commit_header" >:: test_commit_header;
         "test_verify_commit" >:: test_verify_commit;
         "test_verify_commit_other_params" >:: test_verify_commit_other_params;
         "test_record_mac" >:: test_record_mac;
         "test_end_to_end" >:: test_end_to_end;
       ]

let () = run_test_tt_main suite
