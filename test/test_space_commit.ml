open OUnit2
open Atproto.Space_commit
open Atproto.Lt_hash
open Atproto.Cid
open Atproto.Dag_cbor

(* Values from bluesky-social/atproto#6031
   packages/space/src/repo-commit.test.ts and mac.test.ts. *)
let space = "at:space/did:example:space/app.bsky.group/test"
let repo = "did:example:alice"
let rev = "3kbcq3p7ad42a"

(* cids of { text: 'hello' } and { text: 'world' } *)
let cid_a =
  Cid.of_string "bafyreidefdycgbfy3oglcb6ism3eqhyp5llsrpzxjsuac2gsy4mtrtx244"

let cid_b =
  Cid.of_string "bafyreidpw4cbv6gr4ukh33z23pvvrpr3wi4gnpmi4doamlsl3sa4rgri2a"

let text_record s = Dag_cbor.Map [ ("text", Dag_cbor.Text s) ]

let test_record_cids _ =
  assert_bool "hello"
    (Cid.equal cid_a (Cid.create (Dag_cbor.encode (text_record "hello"))));
  assert_bool "world"
    (Cid.equal cid_b (Cid.create (Dag_cbor.encode (text_record "world"))))

let test_element _ =
  assert_equal
    ~printer:(fun x -> x)
    ("n.c.a/1/" ^ Cid.to_string cid_a)
    (Space_commit.element ~collection:"n.c.a" ~rkey:"1" cid_a)

let test_set_hash_ops _ =
  let h =
    Space_commit.add (Lt_hash.empty ()) ~collection:"n.c.a" ~rkey:"1" cid_a
  in
  let expected =
    Lt_hash.add (Lt_hash.empty ())
      (Space_commit.element ~collection:"n.c.a" ~rkey:"1" cid_a)
  in
  assert_bool "add" (Lt_hash.equal h expected);
  (* update = remove prev + add cid *)
  let updated =
    Space_commit.apply_op h
      { collection = "n.c.a"; rkey = "1"; cid = Some cid_b; prev = Some cid_a }
  in
  assert_bool "update"
    (Lt_hash.equal updated (Space_commit.of_records [ ("n.c.a", "1", cid_b) ]));
  let deleted =
    Space_commit.apply_op updated
      { collection = "n.c.a"; rkey = "1"; cid = None; prev = Some cid_b }
  in
  assert_bool "delete -> empty" (Lt_hash.is_empty deleted);
  (* order independent *)
  let ab =
    Space_commit.of_records [ ("n.c.a", "1", cid_a); ("n.c.a", "2", cid_b) ]
  in
  let ba =
    Space_commit.of_records [ ("n.c.a", "2", cid_b); ("n.c.a", "1", cid_a) ]
  in
  assert_bool "order" (Lt_hash.equal ab ba);
  (* same cid under another path differs *)
  assert_bool "path matters"
    (not
       (Lt_hash.equal
          (Space_commit.of_records [ ("n.c.a", "1", cid_a) ])
          (Space_commit.of_records [ ("n.c.a", "2", cid_a) ])))

let test_make_and_matches _ =
  let h = Space_commit.of_records [ ("n.c.a", "1", cid_a) ] in
  let c = Space_commit.make ~space ~repo ~rev h in
  assert_equal 1 c.ver;
  assert_equal ~printer:(fun x -> x) (Lt_hash.hash h) c.data;
  assert_bool "matches" (Space_commit.matches h c);
  assert_bool "mismatch"
    (not
       (Space_commit.matches
          (Space_commit.add h ~collection:"n.c.a" ~rkey:"2" cid_b)
          c));
  assert_raises
    (Space_commit.Invalid
       "commit space must be a space ref: \
        at://did:example:space/space/app.bsky.group/test") (fun () ->
      Space_commit.make
        ~space:"at://did:example:space/space/app.bsky.group/test" ~repo ~rev h)

let test_check _ =
  let c = Space_commit.make ~space ~repo ~rev (Lt_hash.empty ()) in
  Space_commit.check ~space ~repo c;
  assert_raises
    (Space_commit.Invalid "commit is for another repo: did:example:alice")
    (fun () -> Space_commit.check ~space ~repo:"did:example:bob" c);
  assert_raises
    (Space_commit.Invalid ("commit is for another space: " ^ space))
    (fun () ->
      Space_commit.check
        ~space:"at:space/did:example:space/app.bsky.group/other" ~repo c);
  assert_raises (Space_commit.Invalid "unsupported commit version: 2")
    (fun () -> Space_commit.check ~space ~repo { c with ver = 2 })

let test_json_cbor_roundtrip _ =
  let c =
    { Space_commit.ver = 1; repo; space; rev; data = String.make 32 '\x01' }
  in
  let j = Space_commit.to_json c in
  assert_equal ~printer:Yojson.Safe.to_string
    (`Assoc
      [ ("$bytes", `String "AQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQE") ])
    (Yojson.Safe.Util.member "data" j);
  assert_equal c (Space_commit.of_json j);
  assert_equal c
    (Space_commit.of_cbor (Space_commit.to_cbor ~type_:"atproto-space-repo" c));
  assert_raises (Space_commit.Invalid "commit data must be 32 bytes") (fun () ->
      Space_commit.of_cbor (Space_commit.to_cbor { c with data = "short" }))

let suite =
  "space_commit"
  >::: [
         "test_record_cids" >:: test_record_cids;
         "test_element" >:: test_element;
         "test_set_hash_ops" >:: test_set_hash_ops;
         "test_make_and_matches" >:: test_make_and_matches;
         "test_check" >:: test_check;
         "test_json_cbor_roundtrip" >:: test_json_cbor_roundtrip;
       ]

let () = run_test_tt_main suite
