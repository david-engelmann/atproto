(* A tour of AT Protocol Spaces (permissioned data,
   bluesky-social/atproto#6031, experimental) against real servers: the
   official TypeScript PDS acting as space host, started by
   scripts/local-spaces.sh. This program is a client. It runs no PDS
   and no space host.

     ./scripts/local-spaces.sh up        # or SPACE_ENV_DOCKER=1 ...
     eval "$(./scripts/local-spaces.sh env)"
     dune exec -- examples/spaces_tour.exe

   The network has two PDSes and a PLC directory: alice.test and
   carol.test live on the first PDS, bob.test2 on the second. A
   lexicon authority in the network publishes the com.example.group
   space type.

   The tour:
     1. Log in with password sessions (an app would use OAuth and ask
        for the [space:] scope printed in step 2).
     2. alice creates a member space and adds bob.
     3. alice and bob each write a record into their own repo in the
        space, each on their own PDS.
     4. bob reads alice's record from the other PDS with a space
        credential; the record is checked against alice's MAC.
     5. bob lists the writer set and syncs alice's repo incrementally.
     6. carol, who is not a member, is refused.
     7. alice deletes the space. *)

open Atproto.Session
open Atproto.Space_xrpc
open Atproto.Space_sync
open Atproto.Oauth_scope
open Atproto.Dag_cbor
module Space_uri = Atproto.At_uri.Space

let env name =
  match Sys.getenv_opt name with
  | Some v when String.trim v <> "" -> Some (String.trim v)
  | _ -> None

let space_type = "com.example.group"
let post = "com.example.groupPost"

let record text =
  `Assoc
    [
      ("$type", `String post);
      ("text", `String text);
      ("createdAt", `String "2026-12-10T00:00:00.000Z");
    ]

(* The text field of a record value as the space returns it
   (DAG-CBOR in a repo snapshot, JSON from getRecord). *)
let text_of_json = function
  | `Assoc kv -> (
      match List.assoc_opt "text" kv with Some (`String s) -> s | _ -> "")
  | _ -> ""

let text_of_cbor v = text_of_json (Dag_cbor.to_yojson v)

type user = { name : string; pds : Space_xrpc.pds; did : string }

let login ~origin name password =
  let s = Session.create_session ~host:origin name password in
  { name; pds = Space_xrpc.pds_of_session s; did = s.auth.did }

let tour ~pds1 ~pds2 ~plc =
  let resolver = Space_xrpc.default_resolver ~plc_directory:plc () in
  (* 1. Sessions on each user's own PDS. *)
  let alice = login ~origin:pds1 "alice.test" "alice-pass" in
  let bob = login ~origin:pds2 "bob.test2" "bob-pass" in
  let carol = login ~origin:pds1 "carol.test" "carol-pass" in
  let name_of did =
    match List.find_opt (fun u -> u.did = did) [ alice; bob; carol ] with
    | Some u -> u.name
    | None -> did
  in
  List.iter
    (fun u -> Printf.printf "login    %-10s on %s\n" u.name u.pds.origin)
    [ alice; bob; carol ];
  (* 2. alice creates a space whose members she manages. *)
  let space =
    Space_xrpc.create_space alice.pds ~space_type
      ~policy:(Space_xrpc.memberspace_policy ())
      ()
  in
  let skey =
    match Space_uri.of_string space with
    | Space_uri.Space s -> s.skey
    | Space_uri.Record r -> r.skey
  in
  Printf.printf "space    %s owned by alice, skey %s\n" space_type skey;
  let scope =
    Oauth_scope.Space.scope_needed_for
      (Oauth_scope.Space.target_of_ref space)
      Oauth_scope.Space.Read
  in
  Printf.printf "scope    an OAuth app reading it asks for\n         %s\n" scope;
  Space_xrpc.put_members alice.pds ~space
    [ { did = bob.did; read = true; write = true } ];
  let members, _ = Space_xrpc.list_members alice.pds ~space () in
  List.iter
    (fun (m : Space_xrpc.member) ->
      Printf.printf "member   %s read=%b write=%b\n" (name_of m.did) m.read
        m.write)
    members;
  (* 3. Each writes into their own repo in the space, on their own PDS. *)
  let w =
    Space_xrpc.create_record alice.pds ~space ~repo:alice.did ~collection:post
      ~rkey:"hello" ~record:(record "hello bob") ()
  in
  Printf.printf "write    alice %s/hello\n" post;
  ignore
    (Space_xrpc.create_record bob.pds ~space ~repo:bob.did ~collection:post
       ~rkey:"reply" ~record:(record "hi alice") ());
  Printf.printf "write    bob   %s/reply (on the other PDS)\n" post;
  (* 4. bob reads alice's record across PDSes: the client gets a space
     credential, asks alice's PDS for a MAC, and checks it and the CID. *)
  let bob_reader = Space_xrpc.open_client ~resolver bob.pds space in
  let cid, value =
    Space_xrpc.get_record bob_reader ~repo:alice.did ~collection:post
      ~rkey:"hello"
  in
  if cid <> w.cid then failwith "the record read back has another CID";
  Printf.printf "read     bob reads alice/hello: %S (MAC verified)\n"
    (text_of_json value);
  (* 5. The writer set follows each write once the author's PDS has
     notified the space host, which can land just after the write. *)
  let writer_names () =
    Space_xrpc.writers bob_reader ()
    |> List.filter_map (function
         | Space_xrpc.Repo_write w -> Some (name_of w.repo)
         | Space_xrpc.Repo_removed _ -> None)
    |> List.sort_uniq compare
  in
  let rec settled n =
    let got = writer_names () in
    if List.length got = 2 || n = 0 then got
    else (
      Unix.sleepf 0.2;
      settled (n - 1))
  in
  Printf.printf "writers  %s\n" (String.concat ", " (settled 50));
  let snap = Space_xrpc.repo_snapshot bob_reader ~repo:alice.did in
  Printf.printf "snapshot alice: %d record(s), rev %s\n"
    (List.length snap.records) snap.head.rev;
  ignore
    (Space_xrpc.create_record alice.pds ~space ~repo:alice.did ~collection:post
       ~rkey:"later" ~record:(record "one more") ());
  let known = Hashtbl.create 8 in
  List.iter
    (fun (r : Space_sync.record) ->
      Hashtbl.replace known (r.collection, r.rkey) r.cid)
    snap.records;
  (match
     Space_xrpc.pull_repo bob_reader ~repo:alice.did ~head:snap.head
       ~lookup:(fun c k -> Hashtbl.find_opt known (c, k))
       ()
   with
  | Space_xrpc.Changes ch ->
      List.iter
        (fun (c : Space_sync.change) ->
          Printf.printf "sync     alice %s/%s %s\n" c.collection c.rkey
            (match c.cid with Some _ -> "set" | None -> "deleted"))
        ch.changes
  | Space_xrpc.Snapshot s ->
      Printf.printf "sync     full copy, %d record(s)\n" (List.length s.records)
  | Space_xrpc.Empty -> print_endline "sync     alice has no repo here");
  Space_xrpc.all_records bob_reader
  |> List.map (fun (repo, (r : Space_sync.record)) ->
         (name_of repo, r.collection, r.rkey, text_of_cbor r.value))
  |> List.sort compare
  |> List.iter (fun (who, collection, rkey, text) ->
         Printf.printf "all      %-10s %s/%s %S\n" who collection rkey text);
  (* 6. carol is not a member: the space is hidden from her. *)
  let carol_reader = Space_xrpc.open_client ~resolver carol.pds space in
  (match Space_xrpc.authorize carol_reader with
  | _ -> failwith "carol, not a member, was given a credential"
  | exception Space_xrpc.Xrpc_error (status, error, _) ->
      Printf.printf "refused  carol: HTTP %d %s\n" status error);
  (* 7. alice deletes the space, and its records with it. *)
  Space_xrpc.delete_space alice.pds ~space;
  match
    Space_xrpc.get_record bob_reader ~repo:alice.did ~collection:post
      ~rkey:"hello"
  with
  | _ -> failwith "bob read a record of a deleted space"
  | exception Space_xrpc.Xrpc_error (status, error, _) ->
      Printf.printf "deleted  bob's next read: HTTP %d %s\n" status error

let () =
  match (env "ATP_SPACE_LOCAL", env "ATP_SPACE_PDS", env "ATP_SPACE_PDS2") with
  | Some _, Some pds1, Some pds2 ->
      tour ~pds1 ~pds2
        ~plc:(Option.value ~default:"http://localhost:2582" (env "PLC_ORIGIN"))
  | _ ->
      print_endline
        "spaces_tour: no local space network. Run\n\
        \  ./scripts/local-spaces.sh up\n\
        \  eval \"$(./scripts/local-spaces.sh env)\"\n\
         then run this again."
