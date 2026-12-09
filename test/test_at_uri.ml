open OUnit2
open Atproto.At_uri

let sample_uri_without_search_params : Uri.uri =
  {
    host = "david.host.com";
    path_name = "io.example.song";
    hash = "3yI5-c1z-cc2p-1a";
    search_params = None;
  }

let sample_uri_with_search_params : Uri.uri =
  {
    host = "david.host.com";
    path_name = "io.example.song";
    hash = "3yI5-c1z-cc2p-1a";
    search_params = Some [ ("july", "jackson") ];
  }

let test_sample_uri_with_search_params_host _ =
  match sample_uri_with_search_params with
  | { host; _ } -> OUnit2.assert_equal "david.host.com" host

let test_sample_uri_with_search_params_path_name _ =
  match sample_uri_with_search_params with
  | { path_name; _ } -> OUnit2.assert_equal "io.example.song" path_name

let test_sample_uri_with_search_params_hash _ =
  match sample_uri_with_search_params with
  | { hash; _ } -> OUnit2.assert_equal "3yI5-c1z-cc2p-1a" hash

let test_sample_uri_with_search_params_search_params _ =
  match sample_uri_with_search_params with
  | { search_params; _ } -> (
      match search_params with
      | Some ((param_name, _) :: _) -> OUnit2.assert_equal "july" param_name
      | _ -> OUnit2.assert_failure "expected search params")

let test_sample_uri_without_search_params_host _ =
  match sample_uri_without_search_params with
  | { host; _ } -> OUnit2.assert_equal "david.host.com" host

let test_sample_uri_without_search_params_path_name _ =
  match sample_uri_without_search_params with
  | { path_name; _ } -> OUnit2.assert_equal "io.example.song" path_name

let test_sample_uri_without_search_params_hash _ =
  match sample_uri_without_search_params with
  | { hash; _ } -> OUnit2.assert_equal "3yI5-c1z-cc2p-1a" hash

let test_sample_uri_without_search_params_search_params _ =
  match sample_uri_without_search_params with
  | { search_params; _ } -> (
      match search_params with
      | None -> OUnit2.assert_equal 1 1
      | Some _ -> OUnit2.assert_failure "did not expect search params")

let test_parse_did_record _ =
  let raw =
    "at://did:plc:xov3uvxfd4to6ev3ak5g5uxk/app.bsky.feed.post/3jyf6gx25eb27"
  in
  let u = Uri.of_string raw in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "did:plc:xov3uvxfd4to6ev3ak5g5uxk" u.authority;
  OUnit2.assert_equal (Some "app.bsky.feed.post") u.collection;
  OUnit2.assert_equal (Some "3jyf6gx25eb27") u.rkey;
  OUnit2.assert_equal ~printer:(fun x -> x) raw (Uri.to_string u)

let test_parse_handle_authority _ =
  let u = Uri.of_string "at://jay.bsky.team/app.bsky.actor.profile/self" in
  OUnit2.assert_equal ~printer:(fun x -> x) "jay.bsky.team" u.authority;
  OUnit2.assert_equal (Some "self") u.rkey

let test_legacy_roundtrip _ =
  let u = Uri.of_legacy sample_uri_with_search_params in
  let back = Uri.to_legacy u in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    sample_uri_with_search_params.host back.host;
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    sample_uri_with_search_params.path_name back.path_name

(* Space URIs as merged in bluesky-social/atproto#6031
   (packages/syntax/tests/aturi.test.ts, packages/space mac tests). *)
let official_space = "at:space/did:example:space/app.bsky.group/test"

let official_record =
  "at:space/did:example:space/app.bsky.group/test/did:example:alice/app.bsky.feed.post/3jzfcijpj2z2a"

let test_space_uri_roundtrip _ =
  let u = Space.of_string official_space in
  OUnit2.assert_bool "not a record" (not (Space.is_record u));
  let s = Space.space_of u in
  OUnit2.assert_equal ~printer:(fun x -> x) "did:example:space" s.space_did;
  OUnit2.assert_equal ~printer:(fun x -> x) "app.bsky.group" s.space_type;
  OUnit2.assert_equal ~printer:(fun x -> x) "test" s.skey;
  OUnit2.assert_equal ~printer:(fun x -> x) official_space (Space.to_string u);
  OUnit2.assert_bool "is a space ref" (Space.is_space_ref official_space);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    official_space
    (Space.ref_to_string (Space.ref_of_string official_space))

let test_space_record_uri_roundtrip _ =
  let u = Space.of_string official_record in
  OUnit2.assert_bool "is a record" (Space.is_record u);
  OUnit2.assert_bool "record URI is not a space ref"
    (not (Space.is_space_ref official_record));
  match u with
  | Space.Space _ -> OUnit2.assert_failure "expected record"
  | Space.Record r ->
      OUnit2.assert_equal ~printer:(fun x -> x) "did:example:space" r.space_did;
      OUnit2.assert_equal ~printer:(fun x -> x) "did:example:alice" r.author_did;
      OUnit2.assert_equal
        ~printer:(fun x -> x)
        "app.bsky.feed.post" r.collection;
      OUnit2.assert_equal ~printer:(fun x -> x) "3jzfcijpj2z2a" r.rkey;
      OUnit2.assert_equal
        ~printer:(fun x -> x)
        official_record (Space.to_string u);
      OUnit2.assert_equal
        ~printer:(fun x -> x)
        official_space
        (Space.to_string (Space.Space (Space.space_of u)))

let test_space_builders _ =
  let s =
    Space.space ~space_did:"did:example:space" ~space_type:"app.bsky.group"
      ~skey:"test"
  in
  OUnit2.assert_equal ~printer:(fun x -> x) official_space (Space.to_string s);
  let r =
    Space.record ~space_did:"did:example:space" ~space_type:"app.bsky.group"
      ~skey:"test" ~author_did:"did:example:alice"
      ~collection:"app.bsky.feed.post" ~rkey:"3jzfcijpj2z2a"
  in
  OUnit2.assert_equal ~printer:(fun x -> x) official_record (Space.to_string r);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    official_record
    (Space.record_uri (Space.space_of s) ~author_did:"did:example:alice"
       ~collection:"app.bsky.feed.post" ~rkey:"3jzfcijpj2z2a")

let test_space_prefix_distinguishes _ =
  OUnit2.assert_bool "space URI" (Space.is_space_uri official_space);
  OUnit2.assert_bool "record URI" (Space.is_space_uri official_record);
  OUnit2.assert_bool "public URI"
    (not
       (Space.is_space_uri
          "at://did:plc:xov3uvxfd4to6ev3ak5g5uxk/app.bsky.feed.post/3jyf6gx25eb27"));
  (* The pre-#6031 draft form is not a space URI. *)
  OUnit2.assert_bool "draft form"
    (not
       (Space.is_space_uri "at://did:example:space/space/app.bsky.group/test"))

let test_classify _ =
  (match classify official_space with
  | Space u ->
      OUnit2.assert_equal
        ~printer:(fun x -> x)
        official_space (Space.to_string u)
  | Public _ -> OUnit2.assert_failure "expected space");
  (match classify "at://did:example:space/space/app.bsky.group" with
  | Public u -> OUnit2.assert_equal (Some "space") u.collection
  | Space _ -> OUnit2.assert_failure "draft form must classify as public");
  match
    classify
      "at://did:plc:xov3uvxfd4to6ev3ak5g5uxk/app.bsky.feed.post/3jyf6gx25eb27"
  with
  | Public u -> OUnit2.assert_equal (Some "app.bsky.feed.post") u.collection
  | Space _ -> OUnit2.assert_failure "expected public"

let test_space_rejects_public _ =
  OUnit2.assert_raises (Space.Invalid "space URIs must start with at:space/")
    (fun () ->
      ignore
        (Space.of_string
           "at://did:plc:xov3uvxfd4to6ev3ak5g5uxk/app.bsky.feed.post/3jyf6gx25eb27"))

let bad_count =
  Space.Invalid
    "space URI must be at:space/{did}/{type}/{skey} or \
     at:space/{did}/{type}/{skey}/{author}/{collection}/{rkey}"

let test_space_rejects_bad_count _ =
  List.iter
    (fun uri ->
      OUnit2.assert_raises bad_count (fun () -> ignore (Space.of_string uri)))
    [
      "at:space/did:plc:asdf123";
      "at:space/did:plc:asdf123/com.example.group";
      official_space ^ "/did:plc:user1";
      official_space ^ "/did:plc:user1/com.atproto.feed.post";
    ]

let test_space_rejects_query_fragment_slash _ =
  OUnit2.assert_raises (Space.Invalid "query is not allowed on space URIs")
    (fun () -> ignore (Space.of_string (official_space ^ "?foo=1")));
  OUnit2.assert_raises (Space.Invalid "fragment is not allowed on space URIs")
    (fun () -> ignore (Space.of_string (official_space ^ "#frag")));
  OUnit2.assert_raises (Space.Invalid "trailing slash is not allowed")
    (fun () -> ignore (Space.of_string (official_space ^ "/")))

(* aturi-string.test.ts: [${SPACE}#/frag] is valid, [${SPACE}#] is not. *)
let test_space_fragment _ =
  let u, frag =
    Space.of_string_with_fragment (official_record ^ "#/a~1b%20c")
  in
  OUnit2.assert_equal ~printer:(fun x -> x) official_record (Space.to_string u);
  OUnit2.assert_equal (Some "/a~1b c") frag;
  OUnit2.assert_equal None (snd (Space.of_string_with_fragment official_space));
  List.iter
    (fun suffix ->
      match Space.of_string_with_fragment (official_space ^ suffix) with
      | _ -> OUnit2.assert_failure ("accepted fragment " ^ suffix)
      | exception Space.Invalid _ -> ())
    [ "#"; "#frag"; "#/a b"; "#/%zz"; "#/%FF"; "#/a#b" ];
  (* A fragment never makes a space ref. *)
  OUnit2.assert_bool "ref with fragment"
    (not (Space.is_space_ref (official_space ^ "#/frag")))

(* The full pre-#6031 draft form has too many path segments to be a
   public AT URI (aturi-string.test.ts testInvalid). *)
let test_draft_form_rejected _ =
  match classify "at://did:plc:asdf123/space/com.example.group/default" with
  | _ -> OUnit2.assert_failure "draft form must be rejected"
  | exception Failure _ -> ()

(* Rejections from packages/syntax/tests/aturi.test.ts "rejects invalid
   space parts" and "requires the space DID to be a DID". *)
let test_space_rejects_invalid_components _ =
  let sp = "at:space/did:plc:asdf123/com.example.group/default" in
  List.iter
    (fun uri ->
      OUnit2.assert_bool uri
        (match Space.of_string uri with
        | _ -> false
        | exception Space.Invalid _ -> true))
    [
      "at:space/did:plc:asdf123/short/default";
      "at:space/did:plc:asdf123/com.example.group/..";
      sp ^ "/user.bsky.social/com.atproto.feed.post/abc123";
      sp ^ "/did:plc:user1/short/abc123";
      sp ^ "/did:plc:user1/com.atproto.feed.post/..";
      "at:space/user.bsky.social/com.example.group/default";
      "at:space/did:plc/com.example.group/default";
    ];
  OUnit2.assert_bool "valid ref" (Space.is_space_ref sp)

let suite =
  "at_uri"
  >::: [
         "test_sample_uri_with_search_params_host"
         >:: test_sample_uri_with_search_params_host;
         "test_sample_uri_with_search_params_path_name"
         >:: test_sample_uri_with_search_params_path_name;
         "test_sample_uri_with_search_params_hash"
         >:: test_sample_uri_with_search_params_hash;
         "test_sample_uri_with_search_params_search_params"
         >:: test_sample_uri_with_search_params_search_params;
         "test_sample_uri_without_search_params_host"
         >:: test_sample_uri_without_search_params_host;
         "test_sample_uri_without_search_params_path_name"
         >:: test_sample_uri_without_search_params_path_name;
         "test_sample_uri_without_search_params_hash"
         >:: test_sample_uri_without_search_params_hash;
         "test_sample_uri_without_search_params_search_params"
         >:: test_sample_uri_without_search_params_search_params;
         "test_parse_did_record" >:: test_parse_did_record;
         "test_parse_handle_authority" >:: test_parse_handle_authority;
         "test_legacy_roundtrip" >:: test_legacy_roundtrip;
         "test_space_uri_roundtrip" >:: test_space_uri_roundtrip;
         "test_space_record_uri_roundtrip" >:: test_space_record_uri_roundtrip;
         "test_space_builders" >:: test_space_builders;
         "test_space_prefix_distinguishes" >:: test_space_prefix_distinguishes;
         "test_classify" >:: test_classify;
         "test_space_rejects_public" >:: test_space_rejects_public;
         "test_space_rejects_bad_count" >:: test_space_rejects_bad_count;
         "test_space_rejects_query_fragment_slash"
         >:: test_space_rejects_query_fragment_slash;
         "test_space_rejects_invalid_components"
         >:: test_space_rejects_invalid_components;
         "test_space_fragment" >:: test_space_fragment;
         "test_draft_form_rejected" >:: test_draft_form_rejected;
       ]

let () = run_test_tt_main suite
