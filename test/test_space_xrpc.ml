open OUnit2
open Atproto.Space_xrpc
open Atproto.Space_credential
open Atproto.Space_mac
open Atproto.Space_commit
open Atproto.Space_sync
open Atproto.Did_key
open Atproto.Cid
open Atproto.Dag_cbor
open Atproto.Lt_hash
open Atproto.Base64url

let pp x = x
let js = Yojson.Safe.to_string
let space = "at:space/did:example:space/com.example.forum/general"
let space_did = "did:example:space"
let alice = "did:example:alice"
let bob = "did:example:bob"
let carol = "did:example:carol"
let rev1 = "3lbcq3p7ad22a"
let rev2 = "3lbcq3p7ad22b"

(* ---- NSIDs ---- *)

let test_nsids_match_snapshot _ =
  (* Every spaces NSID in the official pin, plus reserveKemKey. *)
  let j = Yojson.Safe.from_file "../lexicons/official-nsids.json" in
  let open Yojson.Safe.Util in
  let is_space id =
    List.exists
      (fun prefix ->
        String.length id > String.length prefix
        && String.sub id 0 (String.length prefix) = prefix)
      [
        "com.atproto.space.";
        "com.atproto.memberspace.";
        "com.atproto.managedspace.";
        "com.atproto.personalspace.";
      ]
    || id = "com.atproto.server.reserveKemKey"
  in
  let ids =
    member "nsids" j |> to_list
    |> List.map (fun e -> to_string (member "id" e))
    |> List.filter is_space |> List.sort String.compare
  in
  assert_equal ~printer:(String.concat ", ") ids
    (List.sort String.compare Space_xrpc.all_nsids);
  assert_equal 35 (List.length ids)

(* ---- Bodies ---- *)

let test_bodies _ =
  assert_equal ~printer:js
    (Yojson.Safe.from_string
       {|{"spaceType":"com.example.forum","skey":"general","policy":{"$type":"com.atproto.memberspace.policy","publicRead":true}}|})
    (Space_xrpc.create_space_body ~space_type:"com.example.forum"
       ~skey:"general"
       ~policy:(Space_xrpc.memberspace_policy ~public_read:true ())
       ());
  assert_equal ~printer:js
    (Yojson.Safe.from_string
       {|{"space":"at:space/did:example:space/com.example.forum/general","credentialKey":"did:key:zDnaK","delegationToken":"tok","notify":{"endpoint":"https://sync.example","token":"t"}}|})
    (Space_xrpc.authorize_space_sync_body ~space ~credential_key:"did:key:zDnaK"
       ~delegation_token:"tok"
       ~notify:{ endpoint = "https://sync.example"; token = "t" }
       ());
  assert_raises
    (Space_xrpc.Invalid "notify token must be at most 512 characters")
    (fun () ->
      Space_xrpc.authorize_space_sync_body ~space ~credential_key:"k"
        ~notify:
          { endpoint = "https://sync.example"; token = String.make 513 't' }
        ());
  assert_equal
    [
      ("space", space);
      ("repo", alice);
      ("since", rev1);
      ("excludeValues", "true");
    ]
    (Space_xrpc.list_repo_ops_query ~space ~repo:alice ~since:rev1
       ~exclude_values:true ());
  assert_equal ~printer:js
    (Yojson.Safe.from_string
       {|{"$type":"com.atproto.managedspace.policy","managingApp":"did:web:app.example#forum"}|})
    (Space_xrpc.managedspace_policy ~managing_app:"did:web:app.example#forum" ());
  assert_equal (Some "com.atproto.personalspace.policy")
    (Space_xrpc.policy_type (Space_xrpc.personalspace_policy ()));
  assert_raises
    (Space_xrpc.Invalid
       "not a space ref: at://did:example:space/space/com.example.forum/general")
    (fun () ->
      Space_xrpc.space_body
        ~space:"at://did:example:space/space/com.example.forum/general");
  assert_raises (Space_xrpc.Invalid "at most 100 DIDs per call") (fun () ->
      Space_xrpc.remove_members_body ~space (List.init 101 (fun _ -> alice)));
  assert_equal ~printer:pp
    "https://pds.example/xrpc/com.atproto.space.getRecord?space=at%3Aspace%2Fdid%3Aexample%3Aspace%2Fcom.example.forum%2Fgeneral&repo=did%3Aexample%3Aalice&rkey=a%26b%3Dc%2Bd"
    (Space_xrpc.xrpc_url "https://pds.example/" Space_xrpc.get_record_nsid
       [ ("space", space); ("repo", alice); ("rkey", "a&b=c+d") ])

let test_apply_writes_body _ =
  let b =
    Space_xrpc.apply_writes_body ~space ~repo:alice
      [
        Create
          {
            collection = "com.example.post";
            rkey = None;
            value = `Assoc [ ("text", `String "a") ];
          };
        Update
          {
            collection = "com.example.post";
            rkey = "1";
            value = `Assoc [ ("text", `String "b") ];
          };
        Delete { collection = "com.example.post"; rkey = "2" };
      ]
  in
  let open Yojson.Safe.Util in
  assert_equal ~printer:pp space (to_string (member "space" b));
  assert_equal ~printer:pp alice (to_string (member "repo" b));
  let writes = to_list (member "writes" b) in
  assert_equal
    [
      "com.atproto.space.applyWrites#create";
      "com.atproto.space.applyWrites#update";
      "com.atproto.space.applyWrites#delete";
    ]
    (List.map (fun w -> to_string (member "$type" w)) writes)

let test_parsers _ =
  let write =
    Yojson.Safe.from_string
      {|{"$type":"com.atproto.space.defs#repoWrite","repo":"did:example:alice","repoRev":"3lbcq3p7ad22a","data":{"$bytes":"AQID"},"spaceRev":"3lbcq3p7ad22b","prevSpaceRev":"3lbcq3p7ad222"}|}
  in
  (match Space_xrpc.parse_writer_update write with
  | Repo_write w ->
      assert_equal ~printer:pp "\001\002\003" w.data;
      assert_equal (Some "3lbcq3p7ad222") w.prev_space_rev
  | Repo_removed _ -> assert_failure "expected repoWrite");
  let n =
    Space_xrpc.parse_notify_space_update
      (Yojson.Safe.from_string
         {|{"space":"at:space/did:example:space/com.example.forum/general","token":"t","update":{"$type":"com.atproto.space.notifySpaceUpdate#registrationExpired","spaceRev":"3lbcq3p7ad22b"}}|})
  in
  assert_equal (Space_xrpc.Registration_expired rev2) n.update;
  assert_equal ~printer:pp "t" n.notify_token;
  let n =
    Space_xrpc.parse_notify_space_update
      (`Assoc
        [
          ("space", `String space);
          ("token", `String "t");
          ( "update",
            `Assoc
              [
                ( "$type",
                  `String "com.atproto.space.notifySpaceUpdate#spaceDeleted" );
              ] );
        ])
  in
  assert_equal Space_xrpc.Space_deleted n.update;
  let n =
    Space_xrpc.parse_notify_space_update
      (`Assoc
        [ ("space", `String space); ("token", `String "t"); ("update", write) ])
  in
  (match n.update with
  | Writer (Repo_write _) -> ()
  | _ -> assert_failure "expected writer update");
  let spaces, cursor =
    Space_xrpc.parse_list_spaces
      (Yojson.Safe.from_string
         {|{"spaces":[{"space":"at:space/did:example:space/com.example.forum/general","repoRev":"3lbcq3p7ad22a","data":{"$bytes":"AQID"}}],"cursor":"c"}|})
  in
  assert_equal (Some "c") cursor;
  assert_equal (Some "\001\002\003") (List.hd spaces).data;
  assert_equal (space, "t", "c")
    (Space_xrpc.parse_confirm_registration
       (`Assoc
         [
           ("space", `String space);
           ("token", `String "t");
           ("challenge", `String "c");
         ]));
  (* the notification union is open *)
  let n =
    Space_xrpc.parse_notify_space_update
      (`Assoc
        [
          ("space", `String space);
          ("token", `String "t");
          ("update", `Assoc [ ("$type", `String "com.example.future#update") ]);
        ])
  in
  assert_equal (Space_xrpc.Unknown_update "com.example.future#update") n.update;
  let results =
    Space_xrpc.parse_apply_writes
      (Yojson.Safe.from_string
         {|{"results":[
           {"$type":"com.atproto.space.applyWrites#createResult","uri":"u1","cid":"c1","validationStatus":"valid"},
           {"$type":"com.atproto.space.applyWrites#updateResult","uri":"u2","cid":"c2"},
           {"$type":"com.atproto.space.applyWrites#deleteResult"}]}|})
  in
  assert_equal
    [
      Space_xrpc.Created
        { uri = "u1"; cid = "c1"; validation_status = Some "valid" };
      Updated { uri = "u2"; cid = "c2"; validation_status = None };
      Deleted;
    ]
    results;
  assert_raises (Space_xrpc.Invalid "missing field cid") (fun () ->
      Space_xrpc.parse_write_result (`Assoc [ ("uri", `String "u") ]));
  (* malformed responses are Invalid, never Type_error or Failure *)
  assert_raises (Space_xrpc.Invalid "expected an object with field spaces")
    (fun () -> Space_xrpc.parse_list_spaces (`List []));
  assert_raises (Space_xrpc.Invalid "field data is not valid base64") (fun () ->
      Space_xrpc.parse_writer_update
        (`Assoc
          [
            ("$type", `String "com.atproto.space.defs#repoWrite");
            ("repo", `String alice);
            ("repoRev", `String rev1);
            ("data", `Assoc [ ("$bytes", `String "!!") ]);
            ("spaceRev", `String rev1);
          ]));
  assert_raises (Space_xrpc.Invalid "field records must be an array") (fun () ->
      Space_xrpc.parse_list_records (`Assoc [ ("records", `Int 1) ]));
  (* checkAccess, served by a managing app *)
  assert_equal
    (space, Some alice, Some "https://app.example/client-metadata.json")
    (Space_xrpc.parse_check_access_query
       [
         ("space", space);
         ("repo", alice);
         ("clientId", "https://app.example/client-metadata.json");
       ]);
  assert_raises (Space_xrpc.Invalid "repeated parameter space") (fun () ->
      Space_xrpc.parse_check_access_query [ ("space", space); ("space", space) ]);
  assert_equal (true, false)
    (Space_xrpc.parse_check_access
       (Space_xrpc.check_access_response ~read:true ~write:false));
  (* listRepoOps entries are validated *)
  assert_raises (Space_sync.Verification_error "invalid opEntry: missing prev")
    (fun () ->
      Space_sync.parse_op_entry
        (`Assoc
          [
            ("rev", `String rev1);
            ("collection", `String "com.example.post");
            ("rkey", `String "a");
            ("cid", `Null);
          ]));
  assert_raises
    (Space_sync.Verification_error "invalid opEntry: collection must be an NSID")
    (fun () ->
      Space_sync.parse_op_entry
        (`Assoc
          [
            ("rev", `String rev1);
            ("collection", `String "a.b.c/x");
            ("rkey", `String "a");
            ("cid", `Null);
            ("prev", `Null);
          ]))

(* ---- A fake network: the space host, alice's PDS, carol's PDS ---- *)

let () = Mirage_crypto_rng_unix.use_default ()
let space_priv, space_pub = Mirage_crypto_ec.P256.Dsa.generate ()

let space_signing_key =
  Did_key.to_string
    (Did_key.of_p256_octets
       (Mirage_crypto_ec.P256.Dsa.pub_to_octets ~compress:true space_pub))

let alice_kem = Space_mac.kem_keypair_generate ()
let stale_kem = Space_mac.kem_keypair_generate ()
let alice_session = "alice-session"

let post text =
  Dag_cbor.Map
    [
      ("$type", Dag_cbor.Text "com.example.post"); ("text", Dag_cbor.Text text);
    ]

let first = ("com.example.post", rev1, post "hello")
let second = ("com.example.post", rev2, post "second")
let alice_records = ref [ first ]
let blob = "blob bytes"
let cid_of v = snd (Space_sync.serialize_record v)

let alice_commit () =
  let rev =
    match List.rev !alice_records with (_, k, _) :: _ -> k | [] -> rev1
  in
  Space_commit.make ~space ~repo:alice ~rev
    (Space_commit.of_records
       (List.map (fun (c, k, v) -> (c, k, cid_of v)) !alice_records))

type fake = {
  mutable calls : string list;
  mutable fail_next_401 : bool;
  mutable corrupt_mac : bool;
  mutable space_deleted : bool;
  mutable kem_stale : bool;  (** cached KEM key is an old one *)
  mutable kem_missing : bool;  (** cached document has no KEM key *)
  mutable kem_refreshes : int;
  mutable ops_cursor_loop : bool;
  mutable notify : Yojson.Safe.t;  (** [notify] of the last authorization *)
  mutable policy : Yojson.Safe.t;
}

let fake =
  {
    calls = [];
    fail_next_401 = false;
    corrupt_mac = false;
    space_deleted = false;
    kem_stale = false;
    kem_missing = false;
    kem_refreshes = 0;
    ops_cursor_loop = false;
    notify = `Null;
    policy = `Null;
  }

let reset () =
  fake.calls <- [];
  fake.fail_next_401 <- false;
  fake.corrupt_mac <- false;
  fake.space_deleted <- false;
  fake.kem_stale <- false;
  fake.kem_missing <- false;
  fake.kem_refreshes <- 0;
  fake.ops_cursor_loop <- false;
  fake.notify <- `Null;
  alice_records := [ first ]

let json ?(status = 200) ?(headers = []) j =
  { Space_xrpc.status; headers; body = Yojson.Safe.to_string j }

let xrpc_error status name = json ~status (`Assoc [ ("error", `String name) ])
let count call = List.length (List.filter (fun c -> c = call) fake.calls)

let authorize_calls () =
  count "space.example com.atproto.space.authorizeSpaceSync"

(* What a host checks before serving a credential-authenticated read. *)
let check_credential headers ~audience =
  let auth = Option.get (Space_mac.header headers "authorization") in
  let prefix = "Atproto-Space-Credential " in
  assert_equal ~printer:pp prefix (String.sub auth 0 (String.length prefix));
  let jwt =
    String.sub auth (String.length prefix)
      (String.length auth - String.length prefix)
  in
  let t =
    Space_credential.verify ~kind:`Credential ~keys:[ space_signing_key ]
      ~sub:space jwt
  in
  Space_credential.verify_headers ~key_id:(Option.get t.payload.cnf_kid) headers;
  assert_equal ~printer:pp audience
    (Option.get (Space_mac.header headers "atproto-space-audience"))

(* Alice's PDS takes her session for her own repo, a credential otherwise. *)
let check_alice_auth headers =
  match Space_mac.header headers "authorization" with
  | Some a when a = "Bearer " ^ alice_session -> `Session
  | _ ->
      check_credential headers ~audience:alice;
      `Credential

let mac profile headers make =
  let req =
    Option.get
      (Space_mac.parse_request profile
         (Space_mac.header headers "accept-signature"))
  in
  let secret =
    if fake.corrupt_mac then String.make 32 'x'
    else Space_mac.decapsulate alice_kem ~key_share:req.key_share
  in
  make req secret

let commit_mac headers c =
  mac Space_mac.Commit headers (fun req secret ->
      Space_mac.create_commit_headers c req ~shared_secret:secret)

let bytes_field raw =
  `Assoc [ ("$bytes", `String (Base64url.encode_std ~pad:false raw)) ]

let repo_write repo =
  let c = alice_commit () in
  `Assoc
    [
      ("$type", `String "com.atproto.space.defs#repoWrite");
      ("repo", `String repo);
      ("repoRev", `String c.rev);
      ("data", bytes_field c.data);
      ("spaceRev", `String rev1);
    ]

let transport ~meth ~url ~headers ~body =
  let uri = Uri.of_string url in
  let path = Uri.path uri in
  let nsid = String.sub path 6 (String.length path - 6) in
  let q k = Option.get (Uri.get_query_param uri k) in
  fake.calls <- (Uri.host_with_default uri ^ " " ^ nsid) :: fake.calls;
  match (Uri.host uri, meth, nsid) with
  | Some "space.example", "POST", "com.atproto.space.authorizeSpaceSync" ->
      if fake.space_deleted then xrpc_error 400 "SpaceDeleted"
      else
        let b = Yojson.Safe.from_string (Option.get body) in
        let s k = Yojson.Safe.Util.(to_string (member k b)) in
        assert_equal ~printer:pp space (s "space");
        assert_equal ~printer:pp "delegation-token" (s "delegationToken");
        fake.notify <- Yojson.Safe.Util.member "notify" b;
        let cred =
          Space_credential.sign_credential ~sign:(`P256 space_priv)
            ~iss:space_did ~sub:space ~key_id:(s "credentialKey") ()
        in
        json
          (`Assoc [ ("credential", `String cred); ("spaceRev", `String rev1) ])
  | Some "space.example", "GET", "com.atproto.space.listWriters" -> (
      check_credential headers ~audience:space_did;
      (* page 1, then page 2 repeating the cursor *)
      match Uri.get_query_param uri "cursor" with
      | None ->
          json
            (`Assoc
              [
                ( "repos",
                  `List
                    [
                      repo_write alice;
                      `Assoc
                        [
                          ("$type", `String "com.atproto.space.defs#repoFuture");
                          ("repo", `String bob);
                        ];
                    ] );
                ("cursor", `String "c1");
              ])
      | Some _ ->
          json
            (`Assoc
              [
                ( "repos",
                  `List
                    [
                      `Assoc
                        [
                          ("$type", `String "com.atproto.space.defs#repoRemoved");
                          ("repo", `String bob);
                          ("spaceRev", `String rev2);
                        ];
                      repo_write carol;
                    ] );
                ("cursor", `String "c1");
              ]))
  | Some "carol.example", _, _ -> xrpc_error 400 "RepoTakendown"
  | Some "alice.example", "GET", "com.atproto.space.getDelegationToken" ->
      assert_equal `Session (check_alice_auth headers);
      assert_equal ~printer:pp space (q "space");
      json (`Assoc [ ("token", `String "delegation-token") ])
  | Some "alice.example", "GET", "com.atproto.space.getSpace" ->
      assert_equal `Session (check_alice_auth headers);
      json (`Assoc [ ("space", `String space); ("policy", fake.policy) ])
  | Some "alice.example", "POST", "com.atproto.space.updateSpace" ->
      assert_equal `Session (check_alice_auth headers);
      fake.policy <-
        Yojson.Safe.Util.member "policy"
          (Yojson.Safe.from_string (Option.get body));
      json (`Assoc [])
  | Some "alice.example", "GET", _ when fake.fail_next_401 ->
      fake.fail_next_401 <- false;
      xrpc_error 401 "AuthenticationRequired"
  | Some "alice.example", "GET", "com.atproto.space.getRecord" ->
      ignore (check_alice_auth headers);
      let collection = q "collection" and rkey = q "rkey" in
      let _, _, v = List.find (fun (_, k, _) -> k = rkey) !alice_records in
      let cid = cid_of v in
      let record_uri = String.concat "/" [ space; alice; collection; rkey ] in
      let mh =
        match Space_mac.header headers "accept-signature" with
        | None -> []
        | Some _ ->
            mac Space_mac.Record headers (fun req secret ->
                Space_mac.create_record_headers ~uri:record_uri ~cid req
                  ~shared_secret:secret)
      in
      json ~headers:mh
        (`Assoc
          [
            ("uri", `String record_uri);
            ("cid", `String (Cid.to_string cid));
            ("value", Dag_cbor.to_yojson v);
          ])
  | Some "alice.example", "GET", "com.atproto.space.listRecords" ->
      ignore (check_alice_auth headers);
      json
        (`Assoc
          [
            ( "records",
              `List
                (List.map
                   (fun (col, k, v) ->
                     `Assoc
                       [
                         ("collection", `String col);
                         ("rkey", `String k);
                         ("cid", `String (Cid.to_string (cid_of v)));
                         ("value", Dag_cbor.to_yojson v);
                       ])
                   !alice_records) );
          ])
  | Some "alice.example", "GET", "com.atproto.space.getLatestCommit" ->
      ignore (check_alice_auth headers);
      let c = alice_commit () in
      json ~headers:(commit_mac headers c)
        (`Assoc [ ("commit", Space_commit.to_json c) ])
  | Some "alice.example", "GET", "com.atproto.space.getRepo" ->
      ignore (check_alice_auth headers);
      let c = alice_commit () in
      let star =
        Space_sync.write_repo c
          (List.map
             (fun (col, k, v) -> (col, k, fst (Space_sync.serialize_record v)))
             !alice_records)
      in
      { Space_xrpc.status = 200; headers = commit_mac headers c; body = star }
  | Some "alice.example", "GET", "com.atproto.space.listRepoOps" ->
      ignore (check_alice_auth headers);
      let since = q "since" in
      let c = alice_commit () in
      let ops =
        List.filter_map
          (fun (col, k, v) ->
            if k <= since then None
            else
              Some
                (`Assoc
                  [
                    ("rev", `String k);
                    ("collection", `String col);
                    ("rkey", `String k);
                    ("cid", `String (Cid.to_string (cid_of v)));
                    ("prev", `Null);
                  ]))
          !alice_records
      in
      json ~headers:(commit_mac headers c)
        (`Assoc
          ([ ("ops", `List ops); ("commit", Space_commit.to_json c) ]
          @ if fake.ops_cursor_loop then [ ("cursor", `String "again") ] else []
          ))
  | Some "alice.example", "GET", "com.atproto.space.getBlob" ->
      ignore (check_alice_auth headers);
      { Space_xrpc.status = 200; headers = []; body = blob }
  | _ ->
      json ~status:400
        (`Assoc
          [ ("error", `String "InvalidRequest"); ("message", `String nsid) ])

let resolver =
  {
    Space_xrpc.pds_of =
      (fun ~refresh:_ -> function
        | "did:example:space" -> "https://space.example"
        | "did:example:alice" -> "https://alice.example"
        | "did:example:carol" -> "https://carol.example"
        | d -> failwith ("unknown DID " ^ d));
    kem_key_of =
      (fun ~refresh _ ->
        if refresh then fake.kem_refreshes <- fake.kem_refreshes + 1;
        if fake.kem_missing && not refresh then
          raise (Space_mac.Kem_error "no #atproto_kem key")
        else if fake.kem_stale && not refresh then
          Space_mac.kem_key_did stale_kem
        else Space_mac.kem_key_did alice_kem);
  }

let reader () =
  reset ();
  Space_xrpc.open_reader ~transport ~resolver
    ~delegation_token:(fun _ -> Some "delegation-token")
    space

let alice_pds =
  Space_xrpc.pds_with_bearer ~origin:"https://alice.example" ~did:alice
    alice_session

let client () =
  reset ();
  Space_xrpc.open_client ~transport ~resolver alice_pds space

let get_post r rkey =
  Space_xrpc.get_record r ~repo:alice ~collection:"com.example.post" ~rkey

let test_reader_flow _ =
  let r = reader () in
  assert_equal [] fake.calls;
  (match Space_xrpc.list_writers r () with
  | [ Repo_write w ], Some "c1" ->
      assert_equal ~printer:pp alice w.repo;
      assert_equal ~printer:pp (alice_commit ()).data w.data
  | _ -> assert_failure "writers (the unknown kind is skipped)");
  let cid, value = get_post r rev1 in
  assert_equal ~printer:pp (Cid.to_string (cid_of (post "hello"))) cid;
  assert_equal ~printer:js (Dag_cbor.to_yojson (post "hello")) value;
  let commit, records = Space_xrpc.get_repo r ~repo:alice in
  assert_equal ~printer:pp rev1 commit.rev;
  assert_equal 1 (List.length records);
  assert_equal ~printer:pp rev1 (Space_xrpc.get_latest_commit r ~repo:alice).rev;
  assert_equal ~printer:pp blob
    (Space_xrpc.get_blob r ~repo:alice ~cid:(Cid.to_string (Cid.of_blob blob)));
  let other = Cid.to_string (Cid.of_blob "other") in
  assert_raises
    (Space_sync.Verification_error ("blob " ^ other ^ " failed verification"))
    (fun () -> Space_xrpc.get_blob r ~repo:alice ~cid:other);
  (* a record CID is refused before any request *)
  let calls = List.length fake.calls in
  let dag = Cid.to_string (cid_of (post "hello")) in
  assert_raises
    (Space_xrpc.Invalid (dag ^ " is not a raw CID"))
    (fun () -> Space_xrpc.get_blob r ~repo:alice ~cid:dag);
  assert_equal calls (List.length fake.calls);
  (* one authorizeSpaceSync covers every read above *)
  assert_equal ~printer:string_of_int 1 (authorize_calls ())

let test_writers_and_all_records _ =
  let r = reader () in
  let ws = Space_xrpc.writers r () in
  assert_equal ~printer:(String.concat ",") [ alice; bob; carol ]
    (List.map
       (function
         | Space_xrpc.Repo_write w -> w.repo
         | Space_xrpc.Repo_removed w -> w.repo)
       ws);
  (* the repeated cursor ends the listing *)
  assert_equal 2 (count "space.example com.atproto.space.listWriters");
  (* bob was removed; carol's repo is taken down *)
  match Space_xrpc.all_records r with
  | [ (repo, record) ] ->
      assert_equal ~printer:pp alice repo;
      assert_equal ~printer:pp rev1 record.rkey;
      assert_equal 1 (count "carol.example com.atproto.space.getRepo")
  | l -> assert_failure (Printf.sprintf "%d records" (List.length l))

let test_reader_retries_401 _ =
  let r = reader () in
  ignore (Space_xrpc.authorize r);
  fake.fail_next_401 <- true;
  let commit, _ = Space_xrpc.get_repo r ~repo:alice in
  assert_equal ~printer:pp rev1 commit.rev;
  assert_equal ~printer:string_of_int 2 (authorize_calls ())

let test_space_deleted_drops_credential _ =
  let r = reader () in
  ignore (Space_xrpc.authorize r);
  fake.space_deleted <- true;
  (match Space_xrpc.authorize ~renew:true r with
  | _ -> assert_failure "expected SpaceDeleted"
  | exception Space_xrpc.Xrpc_error (400, "SpaceDeleted", _) -> ());
  fake.space_deleted <- false;
  ignore (Space_xrpc.list_writers r ());
  (* the held credential was dropped: a new one is obtained *)
  assert_equal ~printer:string_of_int 3 (authorize_calls ())

let expect_verification_error f =
  match f () with
  | _ -> assert_failure "expected Verification_error"
  | exception Space_sync.Verification_error _ -> ()

let test_reader_rejects_bad_mac _ =
  let r = reader () in
  fake.corrupt_mac <- true;
  expect_verification_error (fun () -> get_post r rev1);
  (* retried once, with the KEM key resolved again *)
  assert_equal 2 (count "alice.example com.atproto.space.getRecord");
  assert_equal 1 fake.kem_refreshes;
  expect_verification_error (fun () -> Space_xrpc.get_repo r ~repo:alice);
  expect_verification_error (fun () ->
      Space_xrpc.get_latest_commit r ~repo:alice)

let test_kem_key_refresh _ =
  (* a rotated key: the first MAC fails, the retry uses the fresh key *)
  let r = reader () in
  fake.kem_stale <- true;
  ignore (get_post r rev1);
  assert_equal 2 (count "alice.example com.atproto.space.getRecord");
  assert_equal 1 fake.kem_refreshes;
  (* a key missing from the cached document is resolved again first *)
  let r = reader () in
  fake.kem_missing <- true;
  ignore (Space_xrpc.get_repo r ~repo:alice);
  assert_equal 1 (count "alice.example com.atproto.space.getRepo");
  assert_equal 1 fake.kem_refreshes

let test_client_own_repo _ =
  let c = client () in
  (* her own repo: the session, no credential; getRecord without a MAC *)
  let cid, _ = get_post c rev1 in
  assert_equal ~printer:pp (Cid.to_string (cid_of (post "hello"))) cid;
  let commit, _ = Space_xrpc.get_repo c ~repo:alice in
  assert_equal ~printer:pp rev1 commit.rev;
  assert_equal 1 (List.length (Space_xrpc.records c ~repo:alice ()));
  assert_equal ~printer:string_of_int 0 (authorize_calls ());
  (* the space host still needs a credential, from a delegation token *)
  ignore (Space_xrpc.list_writers c ());
  assert_equal ~printer:string_of_int 1 (authorize_calls ());
  assert_equal 1 (count "alice.example com.atproto.space.getDelegationToken");
  assert_raises (Space_xrpc.Invalid "open_client needs the session's DID")
    (fun () ->
      Space_xrpc.open_client ~transport ~resolver
        (Space_xrpc.pds_with_bearer ~origin:"https://alice.example" "t")
        space)

let test_pull_repo _ =
  let r = reader () in
  (* no head: a full, verified snapshot *)
  let head =
    match Space_xrpc.pull_repo r ~repo:alice ~lookup:(fun _ _ -> None) () with
    | Snapshot s ->
        assert_equal 1 (List.length s.records);
        assert_equal ~printer:pp rev1 s.head.rev;
        s.head
    | _ -> assert_failure "expected snapshot"
  in
  assert_equal
    (Lt_hash.state
       (Space_commit.of_records
          [ ("com.example.post", rev1, cid_of (post "hello")) ]))
    head.state;
  (* alice writes again: incremental from that head *)
  alice_records := [ first; second ];
  let lookup _ rkey =
    if rkey = rev1 then Some (cid_of (post "hello")) else None
  in
  (match Space_xrpc.pull_repo r ~repo:alice ~head ~lookup () with
  | Changes ch ->
      assert_equal ~printer:pp rev2 ch.head.rev;
      assert_equal 1 (List.length ch.changes);
      let c = List.hd ch.changes in
      assert_equal ~printer:pp rev2 c.rkey;
      (* the log omitted the value; it came from a verified getRecord *)
      assert_equal ~printer:js
        (Dag_cbor.to_yojson (post "second"))
        (Option.get c.record)
  | _ -> assert_failure "expected changes");
  (* a log that repeats its cursor is a gap: fall back to a snapshot *)
  fake.ops_cursor_loop <- true;
  assert_raises
    (Space_sync.Repo_gap ("repo " ^ alice ^ " operation log repeated its cursor"))
    (fun () -> Space_xrpc.sync_repo r ~repo:alice ~head ~lookup);
  match Space_xrpc.pull_repo r ~repo:alice ~head ~lookup () with
  | Snapshot s -> assert_equal ~printer:pp rev2 s.commit.rev
  | _ -> assert_failure "expected a snapshot fallback"

(* What a syncer does with notifications: register, then treat each
   [notifySpaceUpdate] as a hint to pull from the head it holds. *)
let test_notified_sync _ =
  reset ();
  let asked = ref [] in
  let r =
    Space_xrpc.open_reader ~transport ~resolver
      ~delegation_token:(fun _ -> Some "delegation-token")
      ~notify:(fun space_ref ->
        asked := space_ref :: !asked;
        Some { endpoint = "https://sync.example/xrpc"; token = "secret" })
      space
  in
  let registration =
    `Assoc
      [
        ("endpoint", `String "https://sync.example/xrpc");
        ("token", `String "secret");
      ]
  in
  ignore (Space_xrpc.authorize r);
  assert_equal [ space ] !asked;
  assert_equal ~printer:js registration fake.notify;
  (* every renewal registers again *)
  fake.notify <- `Null;
  ignore (Space_xrpc.authorize ~renew:true r);
  assert_equal ~printer:js registration fake.notify;
  let held = (Space_xrpc.repo_snapshot r ~repo:alice).head in
  alice_records := [ first; second ];
  let n =
    Space_xrpc.parse_notify_space_update
      (`Assoc
        [
          ("space", `String space);
          ("token", `String "secret");
          ("update", repo_write alice);
        ])
  in
  let lookup _ rkey =
    if rkey = rev1 then Some (cid_of (post "hello")) else None
  in
  let pull head =
    match Space_xrpc.pull_repo r ~repo:alice ~head ~lookup () with
    | Changes ch -> ch
    | _ -> assert_failure "expected changes"
  in
  fake.calls <- [];
  (match n.update with
  | Writer (Repo_write w) -> (
      let ch = pull held in
      assert_equal [ rev2 ]
        (List.map (fun (c : Space_sync.change) -> c.rkey) ch.changes);
      (* the pull ends where the notification said the repo is *)
      assert_equal ~printer:pp w.repo_rev ch.head.rev;
      assert_equal ~printer:String.escaped w.data ch.commit.data;
      (* the same notification again: nothing new, no full copy *)
      let known _ rkey =
        List.assoc_opt rkey
          [ (rev1, cid_of (post "hello")); (rev2, cid_of (post "second")) ]
      in
      let again =
        Space_xrpc.pull_repo r ~repo:alice ~head:ch.head ~lookup:known ()
      in
      match again with
      | Changes { changes = []; head; _ } ->
          assert_equal ~printer:pp rev2 head.rev
      | _ -> assert_failure "expected no changes")
  | _ -> assert_failure "expected a repo write");
  assert_equal 0 (count "alice.example com.atproto.space.getRepo")

let test_reader_without_notify _ =
  let r = reader () in
  ignore (Space_xrpc.authorize r);
  assert_equal ~printer:js `Null fake.notify

let test_update_policy _ =
  reset ();
  fake.policy <- Space_xrpc.memberspace_policy ~public_read:false ();
  let memberspace = "com.atproto.memberspace.policy" in
  let set_public = function
    | `Assoc fs ->
        `Assoc (("publicRead", `Bool true) :: List.remove_assoc "publicRead" fs)
    | p -> p
  in
  let next =
    Space_xrpc.update_policy ~transport alice_pds ~space
      ~expected_type:memberspace set_public
  in
  assert_equal ~printer:js next fake.policy;
  assert_equal (Some memberspace) (Space_xrpc.policy_type next);
  assert_equal (`Bool true) (Yojson.Safe.Util.member "publicRead" next);
  (* a policy without $type keeps the current one *)
  let next =
    Space_xrpc.update_policy ~transport alice_pds ~space (fun _ ->
        `Assoc [ ("publicWrite", `Bool true) ])
  in
  assert_equal (Some memberspace) (Space_xrpc.policy_type next);
  assert_raises
    (Space_xrpc.Invalid ("unsupported space policy: " ^ memberspace))
    (fun () ->
      Space_xrpc.update_policy ~transport alice_pds ~space
        ~expected_type:"com.atproto.managedspace.policy" Fun.id);
  assert_raises
    (Space_xrpc.Invalid
       "update_policy cannot change the $type (use update_space)") (fun () ->
      Space_xrpc.update_policy ~transport alice_pds ~space (fun _ ->
          Space_xrpc.personalspace_policy ()))

let test_xrpc_error _ =
  let r = reader () in
  match Space_xrpc.list_blobs r ~repo:alice () with
  | _ -> assert_failure "expected Xrpc_error"
  | exception
      Space_xrpc.Xrpc_error
        (400, "InvalidRequest", Some "com.atproto.space.listBlobs") ->
      ()

let suite =
  "space_xrpc"
  >::: [
         "test_nsids_match_snapshot" >:: test_nsids_match_snapshot;
         "test_bodies" >:: test_bodies;
         "test_apply_writes_body" >:: test_apply_writes_body;
         "test_parsers" >:: test_parsers;
         "test_reader_flow" >:: test_reader_flow;
         "test_writers_and_all_records" >:: test_writers_and_all_records;
         "test_reader_retries_401" >:: test_reader_retries_401;
         "test_space_deleted_drops_credential"
         >:: test_space_deleted_drops_credential;
         "test_reader_rejects_bad_mac" >:: test_reader_rejects_bad_mac;
         "test_kem_key_refresh" >:: test_kem_key_refresh;
         "test_client_own_repo" >:: test_client_own_repo;
         "test_pull_repo" >:: test_pull_repo;
         "test_notified_sync" >:: test_notified_sync;
         "test_reader_without_notify" >:: test_reader_without_notify;
         "test_update_policy" >:: test_update_policy;
         "test_xrpc_error" >:: test_xrpc_error;
       ]

let () = run_test_tt_main suite
