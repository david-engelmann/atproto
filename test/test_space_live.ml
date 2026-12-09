open OUnit2
open Atproto.Space_xrpc
open Atproto.Space_sync
open Atproto.Cid
open Atproto.Dag_cbor

(* Spaces interop against the official TypeScript PDS (the space host of
   bluesky-social/atproto#6031), run by scripts/local-spaces.sh: PLC,
   pds1 (alice.test, carol.test) and pds2 (bob.test2), seeded by
   @atproto/dev-env's multi-PDS network, whose lexicon authority
   publishes the [com.example.group] space type.

   Skips unless ATP_SPACE_LOCAL=1. With ATP_REQUIRE_SPACE_LOCAL=1 an
   unreachable stack fails instead of skipping. *)

module Space_uri = Atproto.At_uri.Space

let env_truthy name =
  match Sys.getenv_opt name with
  | Some v ->
      List.mem
        (String.lowercase_ascii (String.trim v))
        [ "1"; "true"; "yes"; "on" ]
  | None -> false

let env_or name default =
  match Sys.getenv_opt name with
  | Some v when String.trim v <> "" -> String.trim v
  | _ -> default

let pds1 () = env_or "ATP_SPACE_PDS" "http://localhost:2583"
let pds2 () = env_or "ATP_SPACE_PDS2" ""
let plc () = env_or "PLC_ORIGIN" "http://localhost:2582"
let space_type = "com.example.group"
let post_collection = "com.example.groupPost"
let note_collection = "com.example.groupNote"
let js = Yojson.Safe.to_string
let pp x = x

let skip_or_fail msg =
  if env_truthy "ATP_REQUIRE_SPACE_LOCAL" then failwith msg
  else skip_if true msg

let gate () =
  skip_if
    (not (env_truthy "ATP_SPACE_LOCAL"))
    "ATP_SPACE_LOCAL not set (run scripts/local-spaces.sh up)";
  if pds2 () = "" then
    skip_or_fail
      "ATP_SPACE_PDS2 not set (source docker/space-env/generated.env)";
  match
    Space_xrpc.cohttp_transport ~meth:"GET"
      ~url:
        (Space_xrpc.xrpc_url (pds1 ()) "com.atproto.server.describeServer" [])
      ~headers:[] ~body:None
  with
  | { status = 200; _ } -> ()
  | { status; _ } ->
      skip_or_fail (Printf.sprintf "space PDS answered HTTP %d" status)
  | exception e ->
      skip_or_fail ("space PDS unreachable: " ^ Printexc.to_string e)

let () =
  Printexc.register_printer (function
    | Space_xrpc.Xrpc_error (status, name, message) ->
        Some
          (Printf.sprintf "Xrpc_error(%d, %s, %s)" status name
             (Option.value ~default:"" message))
    | _ -> None)

let resolver () = Space_xrpc.default_resolver ~plc_directory:(plc ()) ()

let json_post ?(headers = []) origin nsid body =
  let r =
    Space_xrpc.cohttp_transport ~meth:"POST"
      ~url:(Space_xrpc.xrpc_url origin nsid [])
      ~headers:(("Content-Type", "application/json") :: headers)
      ~body:(Some (js body))
  in
  if r.status <> 200 then
    failwith (Printf.sprintf "%s: HTTP %d %s" nsid r.status r.body);
  Yojson.Safe.from_string r.body

type actor = { did : string; pds : Space_xrpc.pds; token : string }

let login origin handle password =
  let j =
    json_post origin "com.atproto.server.createSession"
      (`Assoc
        [ ("identifier", `String handle); ("password", `String password) ])
  in
  let open Yojson.Safe.Util in
  let did = to_string (member "did" j) in
  let token = to_string (member "accessJwt" j) in
  { did; token; pds = Space_xrpc.pds_with_bearer ~origin ~did token }

let alice () = login (pds1 ()) "alice.test" "alice-pass"
let carol () = login (pds1 ()) "carol.test" "carol-pass"
let bob () = login (pds2 ()) "bob.test2" "bob-pass"

let post ?(collection = post_collection) text =
  `Assoc
    [
      ("$type", `String collection);
      ("text", `String text);
      ("createdAt", `String "2026-12-09T00:00:00.000Z");
    ]

let text_of = function
  | `Assoc kv -> (
      match List.assoc_opt "text" kv with Some (`String s) -> s | _ -> "")
  | _ -> ""

let cbor_text v =
  match v with
  | Dag_cbor.Map kv -> (
      match List.assoc_opt "text" kv with
      | Some (Dag_cbor.Text s) -> s
      | _ -> "")
  | _ -> ""

let new_space ?(policy = Space_xrpc.memberspace_policy ()) owner =
  Space_xrpc.create_space owner.pds ~space_type ~policy ()

let xrpc_error_name f =
  match f () with
  | _ -> None
  | exception Space_xrpc.Xrpc_error (_, name, _) -> Some name

let writer_dids r =
  Space_xrpc.writers r ()
  |> List.filter_map (function
       | Space_xrpc.Repo_write w -> Some w.repo
       | Space_xrpc.Repo_removed _ -> None)
  |> List.sort_uniq compare

(* The writer set follows a write through the author's PDS notifying
   the space host, which may land a moment after the write returns. *)
let settled_writer_dids r expected =
  let rec go n =
    let got = writer_dids r in
    if got = expected || n = 0 then got
    else (
      Unix.sleepf 0.2;
      go (n - 1))
  in
  go 50

let expect_xrpc_error what f =
  match xrpc_error_name f with
  | Some name -> name
  | None -> assert_failure (what ^ ": expected an XRPC error")

(* ---- Identity ---- *)

let test_kem_keys _ =
  gate ();
  let a = alice () in
  let r = resolver () in
  let k = r.kem_key_of ~refresh:false a.did in
  assert_bool ("P-256 did:key: " ^ k)
    (String.length k > 13 && String.sub k 0 13 = "did:key:zDnae");
  assert_equal ~printer:pp (pds1 ()) (r.pds_of ~refresh:false a.did);
  let reserved =
    Space_xrpc.reserve_kem_key (Space_xrpc.pds_anonymous ~origin:(pds1 ())) ()
  in
  assert_bool
    ("reserved key: " ^ reserved)
    (String.length reserved > 13 && String.sub reserved 0 13 = "did:key:zDnae")

(* ---- Owner-side management ---- *)

let test_create_and_manage _ =
  gate ();
  let a = alice () and b = bob () in
  let space = new_space a in
  (match Space_uri.of_string space with
  | Space_uri.Space s ->
      assert_equal ~printer:pp a.did s.space_did;
      assert_equal ~printer:pp space_type s.space_type
  | Space_uri.Record _ -> assert_failure "createSpace returned a record URI");
  let policy = Space_xrpc.get_space a.pds ~space in
  assert_equal
    ~printer:(Option.value ~default:"-")
    (Some "com.atproto.memberspace.policy")
    (Space_xrpc.policy_type policy);
  let listed, _ = Space_xrpc.list_spaces a.pds ~space_did:a.did () in
  assert_bool "listSpaces has the space"
    (List.exists (fun (v : Space_xrpc.space_view) -> v.space = space) listed);
  Space_xrpc.put_members a.pds ~space
    [ { did = b.did; read = true; write = true } ];
  let members, _ = Space_xrpc.list_members a.pds ~space () in
  assert_bool "bob is a member"
    (List.exists
       (fun (m : Space_xrpc.member) -> m.did = b.did && m.read && m.write)
       members);
  let updated =
    Space_xrpc.update_policy a.pds ~space
      ~expected_type:"com.atproto.memberspace.policy" (function
      | `Assoc kv ->
          `Assoc
            (("publicRead", `Bool true) :: List.remove_assoc "publicRead" kv)
      | j -> j)
  in
  assert_equal ~printer:js (`Bool true)
    (Yojson.Safe.Util.member "publicRead" updated);
  assert_equal ~printer:js (`Bool true)
    (Yojson.Safe.Util.member "publicRead" (Space_xrpc.get_space a.pds ~space));
  let meta = Space_xrpc.export_space_meta a.pds ~space in
  assert_equal ~printer:pp space meta.space;
  Space_xrpc.delete_space a.pds ~space;
  ignore
    (expect_xrpc_error "getSpace after delete" (fun () ->
         Space_xrpc.get_space a.pds ~space))

(* ---- Own repo writes ---- *)

let test_own_writes _ =
  gate ();
  let a = alice () in
  let space = new_space a in
  let w =
    Space_xrpc.create_record a.pds ~space ~repo:a.did
      ~collection:post_collection ~record:(post "hello") ()
  in
  (match Space_uri.of_string w.uri with
  | Space_uri.Record r ->
      assert_equal ~printer:pp a.did r.author_did;
      assert_equal ~printer:pp post_collection r.collection
  | Space_uri.Space _ -> assert_failure "createRecord returned a space ref");
  ignore (Cid.of_string w.cid);
  let p =
    Space_xrpc.put_record a.pds ~space ~repo:a.did ~collection:note_collection
      ~rkey:"self"
      ~record:(post ~collection:note_collection "pinned")
      ()
  in
  let applied =
    Space_xrpc.apply_writes a.pds ~space ~repo:a.did
      [
        Create
          { collection = post_collection; rkey = Some "a1"; value = post "one" };
        Update
          {
            collection = note_collection;
            rkey = "self";
            value = post ~collection:note_collection "edited";
          };
        Create { collection = post_collection; rkey = None; value = post "two" };
      ]
  in
  (match applied with
  | [ Created _; Updated u; Created _ ] ->
      assert_bool "update changed the cid" (u.cid <> p.cid)
  | _ -> assert_failure "applyWrites results out of shape");
  let v =
    Space_xrpc.get_own_record a.pds ~space ~repo:a.did
      ~collection:note_collection ~rkey:"self"
  in
  assert_equal ~printer:pp "edited"
    (text_of (Yojson.Safe.Util.member "value" v));
  Space_xrpc.delete_record a.pds ~space ~repo:a.did ~collection:post_collection
    ~rkey:"a1";
  let listed, _ = Space_xrpc.list_own_records a.pds ~space ~repo:a.did () in
  assert_equal ~printer:string_of_int 3 (List.length listed);
  let reader = Space_xrpc.open_client ~resolver:(resolver ()) a.pds space in
  let commit = Space_xrpc.get_latest_commit reader ~repo:a.did in
  assert_equal ~printer:pp a.did commit.repo;
  assert_equal ~printer:pp space commit.space;
  let snap = Space_xrpc.repo_snapshot reader ~repo:a.did in
  assert_equal ~printer:string_of_int 3 (List.length snap.records);
  Space_xrpc.clear_records a.pds ~space ~repo:a.did;
  let listed, _ = Space_xrpc.list_own_records a.pds ~space ~repo:a.did () in
  assert_equal ~printer:string_of_int 0 (List.length listed);
  Space_xrpc.delete_space a.pds ~space

(* ---- Cross-PDS reads through a space credential ---- *)

let test_member_reads_across_pdses _ =
  gate ();
  let a = alice () and b = bob () in
  let space = new_space a in
  Space_xrpc.put_members a.pds ~space
    [ { did = b.did; read = true; write = true } ];
  let first =
    Space_xrpc.create_record a.pds ~space ~repo:a.did
      ~collection:post_collection ~rkey:"first" ~record:(post "hello bob") ()
  in
  ignore
    (Space_xrpc.create_record a.pds ~space ~repo:a.did
       ~collection:note_collection ~rkey:"n1"
       ~record:(post ~collection:note_collection "a note")
       ());
  (* bob writes into his own repo on pds2; pds2 checks with pds1. *)
  ignore
    (Space_xrpc.create_record b.pds ~space ~repo:b.did
       ~collection:post_collection ~rkey:"reply" ~record:(post "hi alice") ());
  let rb = Space_xrpc.open_client ~resolver:(resolver ()) b.pds space in
  let held = Space_xrpc.authorize rb in
  ignore held;
  (* alice's repo, read by bob from pds1: MAC- and CID-verified. *)
  let cid, value =
    Space_xrpc.get_record rb ~repo:a.did ~collection:post_collection
      ~rkey:"first"
  in
  assert_equal ~printer:pp first.cid cid;
  assert_equal ~printer:pp "hello bob" (text_of value);
  let listed = Space_xrpc.records rb ~repo:a.did () in
  assert_equal ~printer:string_of_int 2 (List.length listed);
  let only_posts =
    Space_xrpc.records rb ~repo:a.did ~collection:post_collection ()
  in
  assert_equal ~printer:string_of_int 1 (List.length only_posts);
  let commit = Space_xrpc.get_latest_commit rb ~repo:a.did in
  assert_equal ~printer:pp a.did commit.repo;
  let snap = Space_xrpc.repo_snapshot rb ~repo:a.did in
  assert_equal ~printer:string_of_int 2 (List.length snap.records);
  assert_equal ~printer:pp "hello bob"
    (cbor_text
       (List.find
          (fun (r : Space_sync.record) -> r.rkey = "first")
          snap.records)
         .value);
  (* Incremental sync from the snapshot. *)
  ignore
    (Space_xrpc.create_record a.pds ~space ~repo:a.did
       ~collection:post_collection ~rkey:"second" ~record:(post "more") ());
  Space_xrpc.delete_record a.pds ~space ~repo:a.did ~collection:note_collection
    ~rkey:"n1";
  let known = Hashtbl.create 8 in
  List.iter
    (fun (r : Space_sync.record) ->
      Hashtbl.replace known (r.collection, r.rkey) r.cid)
    snap.records;
  let lookup c k = Hashtbl.find_opt known (c, k) in
  (match Space_xrpc.pull_repo rb ~repo:a.did ~head:snap.head ~lookup () with
  | Space_xrpc.Changes ch ->
      let summary =
        List.map
          (fun (c : Space_sync.change) ->
            Printf.sprintf "%s/%s:%s" c.collection c.rkey
              (match c.cid with None -> "deleted" | Some _ -> "set"))
          ch.changes
        |> List.sort compare
      in
      assert_equal ~printer:(String.concat ", ")
        [ note_collection ^ "/n1:deleted"; post_collection ^ "/second:set" ]
        summary;
      assert_bool "head moved" (ch.head.rev <> snap.head.rev)
  | Space_xrpc.Snapshot _ -> assert_failure "expected incremental changes"
  | Space_xrpc.Empty -> assert_failure "repo missing");
  let ops, _, _ = Space_xrpc.list_repo_ops rb ~repo:a.did () in
  assert_bool "op log is non-empty" (ops <> []);
  (* The other direction: alice reads bob's repo on pds2. *)
  let ra = Space_xrpc.open_client ~resolver:(resolver ()) a.pds space in
  let _, v =
    Space_xrpc.get_record ra ~repo:b.did ~collection:post_collection
      ~rkey:"reply"
  in
  assert_equal ~printer:pp "hi alice" (text_of v);
  let bsnap = Space_xrpc.repo_snapshot ra ~repo:b.did in
  assert_equal ~printer:string_of_int 1 (List.length bsnap.records);
  (* The writer set and every record in the space. *)
  let both = List.sort compare [ a.did; b.did ] in
  assert_equal ~printer:(String.concat ", ") both (settled_writer_dids rb both);
  let all = Space_xrpc.all_records rb in
  let texts =
    List.map
      (fun (repo, (r : Space_sync.record)) -> (repo, cbor_text r.value))
      all
    |> List.sort compare
  in
  assert_equal
    ~printer:(fun l -> String.concat ", " (List.map snd l))
    (List.sort compare
       [ (a.did, "hello bob"); (a.did, "more"); (b.did, "hi alice") ])
    texts;
  Space_xrpc.delete_space a.pds ~space

(* ---- Blobs ---- *)

let upload_blob (a : actor) bytes =
  let r =
    Space_xrpc.cohttp_transport ~meth:"POST"
      ~url:(Space_xrpc.xrpc_url (pds1 ()) "com.atproto.repo.uploadBlob" [])
      ~headers:
        [
          ("Content-Type", "image/png"); ("Authorization", "Bearer " ^ a.token);
        ]
      ~body:(Some bytes)
  in
  if r.status <> 200 then failwith ("uploadBlob: " ^ r.body);
  Yojson.Safe.Util.member "blob" (Yojson.Safe.from_string r.body)

let test_blobs _ =
  gate ();
  let a = alice () and b = bob () in
  let space = new_space a in
  Space_xrpc.put_members a.pds ~space
    [ { did = b.did; read = true; write = false } ];
  let bytes = "\x89PNG\r\n\x1a\n" ^ string_of_float (Unix.gettimeofday ()) in
  let blob = upload_blob a bytes in
  let cid =
    Yojson.Safe.Util.(member "$link" (member "ref" blob) |> to_string)
  in
  ignore
    (Space_xrpc.create_record a.pds ~space ~repo:a.did
       ~collection:post_collection
       ~record:
         (`Assoc
           [
             ("$type", `String post_collection);
             ("text", `String "with a blob");
             ("image", blob);
           ])
       ());
  let rb = Space_xrpc.open_client ~resolver:(resolver ()) b.pds space in
  let cids, _ = Space_xrpc.list_blobs rb ~repo:a.did () in
  assert_equal ~printer:(String.concat ", ") [ cid ] cids;
  assert_equal ~printer:String.escaped bytes
    (Space_xrpc.get_blob rb ~repo:a.did ~cid);
  Space_xrpc.delete_space a.pds ~space

(* ---- Access control ---- *)

let test_access_control _ =
  gate ();
  let a = alice () and b = bob () and c = carol () in
  let space = new_space a in
  Space_xrpc.put_members a.pds ~space
    [ { did = b.did; read = true; write = true } ];
  ignore
    (Space_xrpc.create_record a.pds ~space ~repo:a.did
       ~collection:post_collection ~rkey:"r" ~record:(post "secret") ());
  (* carol is not a member: the space is hidden from her. *)
  let rc = Space_xrpc.open_client ~resolver:(resolver ()) c.pds space in
  assert_equal ~printer:pp "SpaceNotFound"
    (expect_xrpc_error "non-member authorize" (fun () ->
         Space_xrpc.authorize rc));
  (* Without a delegation token a private space grants nothing. *)
  let anon = Space_xrpc.open_reader ~resolver:(resolver ()) space in
  assert_equal ~printer:pp "SpaceNotFound"
    (expect_xrpc_error "anonymous authorize" (fun () ->
         Space_xrpc.authorize anon));
  (* carol may write to her own repo in the space, but the authority
     refuses its notification: she never joins the writer set. *)
  ignore
    (Space_xrpc.create_record c.pds ~space ~repo:c.did
       ~collection:post_collection ~record:(post "intrude") ());
  let rb = Space_xrpc.open_client ~resolver:(resolver ()) b.pds space in
  assert_equal ~printer:(String.concat ", ") [ a.did ] (writer_dids rb);
  (* bob can read, until he is removed. *)
  let _, v =
    Space_xrpc.get_record rb ~repo:a.did ~collection:post_collection ~rkey:"r"
  in
  assert_equal ~printer:pp "secret" (text_of v);
  Space_xrpc.remove_members a.pds ~space [ b.did ];
  let fresh = Space_xrpc.open_client ~resolver:(resolver ()) b.pds space in
  ignore
    (expect_xrpc_error "removed member authorize" (fun () ->
         Space_xrpc.authorize fresh));
  (* A public-read space hands a credential to anyone. *)
  ignore
    (Space_xrpc.update_policy a.pds ~space (function
      | `Assoc kv ->
          `Assoc
            (("publicRead", `Bool true) :: List.remove_assoc "publicRead" kv)
      | j -> j));
  let anon = Space_xrpc.open_reader ~resolver:(resolver ()) space in
  let _, v =
    Space_xrpc.get_record anon ~repo:a.did ~collection:post_collection ~rkey:"r"
  in
  assert_equal ~printer:pp "secret" (text_of v);
  (* Deleting the space ends every credential. *)
  Space_xrpc.delete_space a.pds ~space;
  ignore
    (expect_xrpc_error "read after delete" (fun () ->
         Space_xrpc.get_record anon ~repo:a.did ~collection:post_collection
           ~rkey:"r"))

let test_personalspace _ =
  gate ();
  let a = alice () and b = bob () and c = carol () in
  let space = new_space ~policy:(Space_xrpc.personalspace_policy ()) a in
  ignore
    (Space_xrpc.create_record a.pds ~space ~repo:a.did
       ~collection:post_collection ~rkey:"mine" ~record:(post "diary") ());
  ignore
    (Space_xrpc.create_record c.pds ~space ~repo:c.did
       ~collection:post_collection ~record:(post "not tracked") ());
  List.iter
    (fun (who, (x : actor)) ->
      let r = Space_xrpc.open_client ~resolver:(resolver ()) x.pds space in
      assert_equal ~printer:pp "SpaceNotFound"
        (expect_xrpc_error (who ^ " authorize") (fun () ->
             Space_xrpc.authorize r)))
    [ ("bob", b); ("carol", c) ];
  let ra = Space_xrpc.open_client ~resolver:(resolver ()) a.pds space in
  assert_equal ~printer:(String.concat ", ") [ a.did ] (writer_dids ra);
  let _, v =
    Space_xrpc.get_record ra ~repo:a.did ~collection:post_collection
      ~rkey:"mine"
  in
  assert_equal ~printer:pp "diary" (text_of v);
  Space_xrpc.delete_space a.pds ~space

let test_remove_writer _ =
  gate ();
  let a = alice () and b = bob () in
  let space = new_space a in
  Space_xrpc.put_members a.pds ~space
    [ { did = b.did; read = true; write = true } ];
  ignore
    (Space_xrpc.create_record a.pds ~space ~repo:a.did
       ~collection:post_collection ~record:(post "from alice") ());
  ignore
    (Space_xrpc.create_record b.pds ~space ~repo:b.did
       ~collection:post_collection ~record:(post "from bob") ());
  let ra = Space_xrpc.open_client ~resolver:(resolver ()) a.pds space in
  let both = List.sort compare [ a.did; b.did ] in
  assert_equal ~printer:(String.concat ", ") both (settled_writer_dids ra both);
  Space_xrpc.remove_writer a.pds ~space ~repo:b.did;
  let updates = Space_xrpc.writers ra () in
  let last_for did =
    List.fold_left
      (fun acc u ->
        match u with
        | Space_xrpc.Repo_write w when w.repo = did -> Some u
        | Space_xrpc.Repo_removed r when r.repo = did -> Some u
        | _ -> acc)
      None updates
  in
  (match last_for b.did with
  | Some (Space_xrpc.Repo_removed _) -> ()
  | _ -> assert_failure "bob's last writer entry should be a removal");
  let all = Space_xrpc.all_records ra in
  assert_equal ~printer:string_of_int 1 (List.length all);
  assert_equal ~printer:pp a.did (fst (List.hd all));
  Space_xrpc.delete_space a.pds ~space

let suite =
  "space_live"
  >::: [
         "test_kem_keys" >:: test_kem_keys;
         "test_create_and_manage" >:: test_create_and_manage;
         "test_own_writes" >:: test_own_writes;
         "test_member_reads_across_pdses" >:: test_member_reads_across_pdses;
         "test_blobs" >:: test_blobs;
         "test_access_control" >:: test_access_control;
         "test_personalspace" >:: test_personalspace;
         "test_remove_writer" >:: test_remove_writer;
       ]

let () = run_test_tt_main suite
