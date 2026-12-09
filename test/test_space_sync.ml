open OUnit2
open Atproto.Space_sync
open Atproto.Space_commit
open Atproto.Space_mac
open Atproto.Star
open Atproto.Lt_hash
open Atproto.Cid
open Atproto.Dag_cbor

let space = "at:space/did:example:space/app.bsky.group/test"
let repo = "did:example:alice"

let post text =
  Dag_cbor.Map
    [
      ("$type", Dag_cbor.Text "app.bsky.feed.post"); ("text", Dag_cbor.Text text);
    ]

let records =
  [
    ("app.bsky.feed.post", "3kbcq3p7ad42b", post "a");
    ("app.bsky.feed.post", "3kbcq3p7ad42c", post "b");
  ]

let serialized =
  List.map
    (fun (c, k, v) -> (c, k, fst (Space_sync.serialize_record v)))
    records

let commit_for ?(rev = "3kbcq3p7ad42d") recs =
  Space_commit.make ~space ~repo ~rev
    (Space_commit.of_records
       (List.map
          (fun (c, k, v) -> (c, k, snd (Space_sync.serialize_record v)))
          recs))

let raises_verification f =
  match f () with
  | _ -> false
  | exception Space_sync.Verification_error _ -> true

let test_repo_roundtrip _ =
  let commit = commit_for records in
  let star = Space_sync.write_repo commit serialized in
  let got_commit, got = Space_sync.read_repo star in
  assert_equal commit got_commit;
  assert_equal
    [ "3kbcq3p7ad42b"; "3kbcq3p7ad42c" ]
    (List.map (fun (r : Space_sync.record) -> r.rkey) got);
  let meta = (Star.read star).meta in
  (match meta with
  | Dag_cbor.Map fs ->
      assert_equal (Some (Dag_cbor.Text "atproto-space-repo"))
        (List.assoc_opt "$type" fs)
  | _ -> assert_failure "meta");
  let h = Space_sync.head_of_records ~rev:commit.rev got in
  assert_bool "head matches"
    (Space_commit.matches (Lt_hash.of_state h.state) commit)

let test_repo_rejects _ =
  let commit = commit_for records in
  (* a record missing from the archive *)
  assert_bool "incomplete"
    (raises_verification (fun () ->
         Space_sync.read_repo
           (Space_sync.write_repo commit [ List.hd serialized ])));
  (* writer refuses out-of-order records *)
  assert_bool "out of order write"
    (raises_verification (fun () ->
         Space_sync.write_repo commit (List.rev serialized)));
  (* reader refuses out-of-order records *)
  let unordered =
    Star.write
      ~meta:(Space_commit.to_cbor ~type_:"atproto-space-repo" commit)
      (List.rev_map
         (fun (c, k, b) -> { Star.key = c ^ "/" ^ k; value = b })
         serialized)
  in
  assert_bool "out of order read"
    (raises_verification (fun () -> Space_sync.read_repo unordered));
  let wrong_type =
    Star.write
      ~meta:(Space_commit.to_cbor ~type_:"other" commit)
      (List.map
         (fun (c, k, b) -> { Star.key = c ^ "/" ^ k; value = b })
         serialized)
  in
  assert_bool "wrong $type"
    (raises_verification (fun () -> Space_sync.read_repo wrong_type));
  let _, _, first_bytes = List.hd serialized in
  let bad_path =
    Star.write
      ~meta:(Space_commit.to_cbor ~type_:"atproto-space-repo" commit)
      [ { Star.key = "nope"; value = first_bytes } ]
  in
  assert_bool "bad path"
    (raises_verification (fun () -> Space_sync.read_repo bad_path));
  assert_bool "garbage"
    (raises_verification (fun () -> Space_sync.read_repo "nope"))

let test_verify_repo _ =
  let commit = commit_for records in
  let star = Space_sync.write_repo commit serialized in
  let author = Space_mac.kem_keypair_generate () in
  let enc = Space_mac.encapsulate (Space_mac.kem_key_did author) in
  let request =
    Option.get
      (Space_mac.parse_request Commit
         (Some (Space_mac.format_request Commit ~key_share:enc.key_share)))
  in
  let headers =
    Space_mac.create_commit_headers commit request
      ~shared_secret:(Space_mac.decapsulate author ~key_share:enc.key_share)
  in
  let _, got = Space_sync.verify_repo ~space ~repo enc headers star in
  assert_equal 2 (List.length got);
  assert_bool "other repo"
    (raises_verification (fun () ->
         Space_sync.verify_repo ~space ~repo:"did:example:bob" enc headers star));
  assert_raises (Space_mac.Mac_error "MAC does not match") (fun () ->
      Space_sync.verify_repo ~space ~repo
        { enc with shared_secret = String.make 32 'x' }
        headers star);
  (* the commit is checked before any record (consumer.test.ts "verifies
     the commit before reading records") *)
  let broken =
    Star.write
      ~meta:(Space_commit.to_cbor ~type_:"atproto-space-repo" commit)
      [ { Star.key = "app.bsky.feed.post/3kbcq3p7ad42b"; value = "\xff" } ]
  in
  assert_raises (Space_mac.Mac_error "MAC does not match") (fun () ->
      Space_sync.verify_repo ~space ~repo
        { enc with shared_secret = String.make 32 'x' }
        headers broken)

(* Hostile lengths and nesting fail as verification errors, never
   [Invalid_argument] or a stack overflow. *)
let test_hostile_archives _ =
  let commit = commit_for records in
  let with_value value =
    Star.write
      ~meta:(Space_commit.to_cbor ~type_:"atproto-space-repo" commit)
      [ { Star.key = "app.bsky.feed.post/3kbcq3p7ad42b"; value } ]
  in
  List.iter
    (fun (msg, value) ->
      assert_bool msg
        (raises_verification (fun () -> Space_sync.read_repo (with_value value))))
    [
      ("8-byte length", "\x7b\x3f\xff\xff\xff\xff\xff\xff\xff");
      ("text past the end", "\x7a\x7f\xff\xff\xff");
      ("deep nesting", String.make 100_000 '\x81' ^ "\x00");
    ];
  (* a STAR frame length near max_int *)
  assert_raises (Star.Parse_error "unexpected end of archive") (fun () ->
      Star.read (Star.magic ^ Star.encode_varint max_int ^ "x"));
  assert_bool "frame length"
    (raises_verification (fun () ->
         Space_sync.read_repo (Star.magic ^ Star.encode_varint max_int ^ "x")));
  (* an importing host rejects non-canonical records *)
  assert_bool "non-canonical record"
    (raises_verification (fun () ->
         Space_sync.write_repo commit
           [ ("app.bsky.feed.post", "3kbcq3p7ad42b", "\xa1\x61\x61\x18\x01") ]))

let cid_of v = snd (Space_sync.serialize_record v)

let op ?cid ?prev ?value rev rkey =
  {
    Space_sync.op_rev = rev;
    op_collection = "app.bsky.feed.post";
    op_rkey = rkey;
    op_cid = cid;
    op_prev = prev;
    op_value = value;
  }

let test_apply_ops _ =
  let head =
    {
      Space_sync.rev = "3kbcq3p7ad42b";
      state =
        Lt_hash.state
          (Space_commit.of_records
             [ ("app.bsky.feed.post", "3kbcq3p7ad42b", cid_of (post "a")) ]);
    }
  in
  let known = Hashtbl.create 4 in
  Hashtbl.replace known "3kbcq3p7ad42b" (cid_of (post "a"));
  let lookup _ rkey = Hashtbl.find_opt known rkey in
  let final =
    [
      ("app.bsky.feed.post", "3kbcq3p7ad42b", post "a2");
      ("app.bsky.feed.post", "3kbcq3p7ad42c", post "b");
    ]
  in
  let commit = commit_for ~rev:"3kbcq3p7ad42f" final in
  let ops =
    [
      op "3kbcq3p7ad42c" "3kbcq3p7ad42c"
        ~cid:(cid_of (post "b"))
        ~value:(Dag_cbor.to_yojson (post "b"));
      op "3kbcq3p7ad42d" "3kbcq3p7ad42b"
        ~cid:(cid_of (post "a2"))
        ~prev:(cid_of (post "a"));
      op "3kbcq3p7ad42e" "3kbcq3p7ad42j" ~cid:(cid_of (post "tmp"));
      op "3kbcq3p7ad42f" "3kbcq3p7ad42j" ~prev:(cid_of (post "tmp"));
    ]
  in
  let result = Space_sync.apply_ops ~head ~lookup ~commit ops in
  assert_equal ~printer:(fun x -> x) "3kbcq3p7ad42f" result.head.rev;
  assert_bool "state matches"
    (Space_commit.matches (Lt_hash.of_state result.head.state) commit);
  (* create-then-delete is dropped *)
  assert_equal
    [ "3kbcq3p7ad42c"; "3kbcq3p7ad42b" ]
    (List.map (fun (c : Space_sync.change) -> c.rkey) result.changes);
  let updated = List.nth result.changes 1 in
  assert_bool "prev kept" (updated.prev = Some (cid_of (post "a")));
  assert_bool "value omitted" (updated.record = None);
  (* divergence *)
  assert_raises
    (Space_sync.Repo_gap "diverged at app.bsky.feed.post/3kbcq3p7ad42b")
    (fun () -> Space_sync.apply_ops ~head ~lookup:(fun _ _ -> None) ~commit ops);
  assert_raises (Space_sync.Repo_gap "operations are out of order") (fun () ->
      Space_sync.apply_ops ~head ~lookup ~commit
        [ List.nth ops 1; List.nth ops 0 ]);
  assert_raises (Space_sync.Repo_gap "diverged from its commit") (fun () ->
      Space_sync.apply_ops ~head ~lookup ~commit [ List.hd ops ]);
  assert_bool "value mismatch"
    (raises_verification (fun () ->
         Space_sync.apply_ops ~head ~lookup ~commit
           [
             op "3kbcq3p7ad42c" "3kbcq3p7ad42c"
               ~cid:(cid_of (post "b"))
               ~value:(Dag_cbor.to_yojson (post "c"));
           ]))

let test_parse_op_entry _ =
  let cid = Cid.to_string (cid_of (post "b")) in
  let e =
    Space_sync.parse_op_entry
      (`Assoc
        [
          ("rev", `String "3kbcq3p7ad42c");
          ("collection", `String "app.bsky.feed.post");
          ("rkey", `String "x");
          ("cid", `String cid);
          ("prev", `Null);
        ])
  in
  assert_bool "cid" (e.op_cid <> None && e.op_prev = None && e.op_value = None)

let test_space_meta _ =
  let archive =
    {
      Space_sync.space;
      policy =
        Dag_cbor.Map
          [ ("$type", Dag_cbor.Text "com.atproto.memberspace.policy") ];
      policy_state =
        [
          ( "com.atproto.memberspace.member/did:example:bob",
            Dag_cbor.Map
              [ ("read", Dag_cbor.Bool true); ("write", Dag_cbor.Bool false) ]
          );
          ( "com.atproto.memberspace.member/did:example:alice",
            Dag_cbor.Map
              [ ("read", Dag_cbor.Bool true); ("write", Dag_cbor.Bool true) ] );
        ];
      writers =
        [
          {
            Space_sync.did = "did:example:alice";
            repo_rev = "3kbcq3p7ad42b";
            data = String.make 32 'd';
            space_rev = "3kbcq3p7ad42c";
          };
        ];
    }
  in
  let star = Space_sync.write_space_meta archive in
  let got = Space_sync.read_space_meta star in
  assert_equal space got.space;
  assert_equal archive.policy got.policy;
  (* policy state is written in key order *)
  assert_equal
    [
      "com.atproto.memberspace.member/did:example:alice";
      "com.atproto.memberspace.member/did:example:bob";
    ]
    (List.map fst got.policy_state);
  assert_equal archive.writers got.writers;
  let meta =
    Dag_cbor.Map
      [
        ("$type", Dag_cbor.Text "atproto-space-meta");
        ("ver", Dag_cbor.Int 1);
        ("space", Dag_cbor.Text space);
      ]
  in
  let pair k = { Star.key = k; value = Dag_cbor.encode (Dag_cbor.Map []) } in
  assert_bool "missing policy"
    (raises_verification (fun () ->
         Space_sync.read_space_meta (Star.write ~meta [])));
  assert_bool "section out of order"
    (raises_verification (fun () ->
         Space_sync.read_space_meta
           (Star.write ~meta
              [ pair "policy"; pair "writer/did:example:a"; pair "x.y.z/1" ])));
  assert_bool "duplicate key"
    (raises_verification (fun () ->
         Space_sync.read_space_meta
           (Star.write ~meta [ pair "policy"; pair "x.y.z/1"; pair "x.y.z/1" ])))

let suite =
  "space_sync"
  >::: [
         "test_repo_roundtrip" >:: test_repo_roundtrip;
         "test_repo_rejects" >:: test_repo_rejects;
         "test_verify_repo" >:: test_verify_repo;
         "test_hostile_archives" >:: test_hostile_archives;
         "test_apply_ops" >:: test_apply_ops;
         "test_parse_op_entry" >:: test_parse_op_entry;
         "test_space_meta" >:: test_space_meta;
       ]

let () = run_test_tt_main suite
