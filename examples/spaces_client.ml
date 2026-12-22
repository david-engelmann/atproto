(* An offline walkthrough of the AT Protocol Spaces client (permissioned
   data, bluesky-social/atproto#6031, experimental).

     dune exec -- examples/spaces_client.exe

   No network, no account, no API key. Every request the client makes is
   answered by [Pretend] below: canned replies inside this process, built
   with the library's host-side test helpers. It is not a PDS or a space
   host, and this package does not provide one. The keys, signatures,
   MACs, and CIDs are real, so the checks the client runs are too. For
   the same calls against the official PDS, see spaces_tour.ml.

   Alice owns a forum space and has written to it. This program is Bob's
   app:

     1. Name the narrowest OAuth scope that lets it read the forum.
     2. Open the space as Bob and ask to be notified of changes.
     3. Read Alice's record. Her PDS sends a MAC with it; the client
        checks the MAC and the record's CID.
     4. Refuse a record that was changed on the way.
     5. Keep working after Alice rotates her key.
     6. Take a verified copy of Alice's repo, then fetch only what is new
        when a notification says that she wrote again. *)

open Atproto.Space_xrpc
open Atproto.Space_sync
open Atproto.Space_mac
open Atproto.Space_commit
open Atproto.Space_credential
open Atproto.Oauth_scope
open Atproto.Dag_cbor
open Atproto.Cid

let alice = "did:plc:alice22222222222222222222"
let bob = "did:plc:bob2222222222222222222222"
let space_type = "com.example.forum"
let post = "com.example.forum.post"
let forum = Printf.sprintf "at:space/%s/%s/general" alice space_type

(* ---- Canned replies: skip to "Bob's app" for the client code ---- *)

module Pretend = struct
  let () = Mirage_crypto_rng_unix.use_default ()
  let space_key, _ = Mirage_crypto_ec.P256.Dsa.generate ()

  (* The key pair behind #atproto_kem in Alice's DID document, and the
     public key a resolver cached earlier. *)
  let kem = ref (Space_mac.kem_keypair_generate ())
  let cached_kem_key = ref (Space_mac.kem_key_did !kem)
  let rotate_kem_key () = kem := Space_mac.kem_keypair_generate ()

  (* While set, Alice's PDS is not the one answering: the text of a
     record changes and the MAC stays as it was. *)
  let tamper = ref false

  (* Requests seen, latest first. *)
  let log = ref []

  (* Alice's records: rkey (also the revision that wrote it), text. *)
  let records = ref [ ("3lbcq3p7ad22a", "Welcome to the forum") ]
  let write rkey text = records := !records @ [ (rkey, text) ]

  let value text =
    Dag_cbor.Map
      [ ("$type", Dag_cbor.Text post); ("text", Dag_cbor.Text text) ]

  let cid text = snd (Space_sync.serialize_record (value text))

  let commit () =
    let rev, _ = List.nth !records (List.length !records - 1) in
    Space_commit.make ~space:forum ~repo:alice ~rev
      (Space_commit.of_records
         (List.map (fun (rkey, text) -> (post, rkey, cid text)) !records))

  let mac profile headers make =
    let request =
      Option.get
        (Space_mac.parse_request profile
           (Space_mac.header headers "accept-signature"))
    in
    make request
      ~shared_secret:(Space_mac.decapsulate !kem ~key_share:request.key_share)

  let commit_mac headers c =
    mac Space_mac.Commit headers (Space_mac.create_commit_headers c)

  let ok ?(headers = []) body =
    { Space_xrpc.status = 200; headers; body = Yojson.Safe.to_string body }

  let transport ~meth:_ ~url ~headers ~body =
    let uri = Uri.of_string url in
    let nsid = Filename.basename (Uri.path uri) in
    let query k = Option.get (Uri.get_query_param uri k) in
    log := nsid :: !log;
    match nsid with
    | "com.atproto.space.getDelegationToken" ->
        ok (`Assoc [ ("token", `String "delegation-token") ])
    | "com.atproto.space.authorizeSpaceSync" ->
        let key_id =
          Yojson.Safe.(
            Util.(
              from_string (Option.get body)
              |> member "credentialKey" |> to_string))
        in
        let credential =
          Space_credential.sign_credential ~sign:(`P256 space_key) ~iss:alice
            ~sub:forum ~key_id ()
        in
        ok (`Assoc [ ("credential", `String credential) ])
    | "com.atproto.space.getRecord" ->
        let rkey = query "rkey" in
        let text = List.assoc rkey !records in
        let uri = String.concat "/" [ forum; alice; post; rkey ] in
        let headers =
          mac Space_mac.Record headers
            (Space_mac.create_record_headers ~uri ~cid:(cid text))
        in
        let sent = if !tamper then "Send Mallory money" else text in
        ok ~headers
          (`Assoc
            [
              ("uri", `String uri);
              ("cid", `String (Cid.to_string (cid text)));
              ("value", Dag_cbor.to_yojson (value sent));
            ])
    | "com.atproto.space.getRepo" ->
        let c = commit () in
        let archive =
          Space_sync.write_repo c
            (List.map
               (fun (rkey, text) ->
                 (post, rkey, fst (Space_sync.serialize_record (value text))))
               !records)
        in
        { status = 200; headers = commit_mac headers c; body = archive }
    | "com.atproto.space.listRepoOps" ->
        let c = commit () in
        let op (rkey, text) =
          `Assoc
            [
              ("rev", `String rkey);
              ("collection", `String post);
              ("rkey", `String rkey);
              ("cid", `String (Cid.to_string (cid text)));
              ("prev", `Null);
              ("value", Dag_cbor.to_yojson (value text));
            ]
        in
        let since = query "since" in
        ok ~headers:(commit_mac headers c)
          (`Assoc
            [
              ( "ops",
                `List
                  (List.map op (List.filter (fun (r, _) -> r > since) !records))
              );
              ("commit", Space_commit.to_json c);
            ])
    | _ -> failwith ("no canned reply for " ^ nsid)

  (* A real app uses [Space_xrpc.default_resolver ()], which looks DIDs
     up over the network and caches their documents. [refresh] means
     "do not answer from the cache". *)
  let resolver =
    {
      Space_xrpc.pds_of = (fun ~refresh:_ _ -> "https://alice-pds.example");
      kem_key_of =
        (fun ~refresh _ ->
          if refresh then cached_kem_key := Space_mac.kem_key_did !kem;
          !cached_kem_key);
    }

  (* The body the space host POSTs to a registered endpoint. *)
  let notification ~token =
    let c = commit () in
    `Assoc
      [
        ("space", `String forum);
        ("token", `String token);
        ( "update",
          `Assoc
            [
              ("$type", `String "com.atproto.space.defs#repoWrite");
              ("repo", `String alice);
              ("repoRev", `String c.rev);
              ( "data",
                `Assoc
                  [
                    ( "$bytes",
                      `String
                        (Atproto.Base64url.Base64url.encode_std ~pad:false
                           c.data) );
                  ] );
              ("spaceRev", `String c.rev);
            ] );
      ]
end

(* ---- Bob's app ---- *)

let text = function
  | `Assoc fields -> (
      match List.assoc_opt "text" fields with Some (`String s) -> s | _ -> "")
  | _ -> ""

let () =
  (* 1. Ask for no more than the operation needs. *)
  let scope =
    Oauth_scope.Space.scope_needed_for
      (Oauth_scope.Space.target_of_ref forum)
      Oauth_scope.Space.Read
  in
  assert (
    scope
    = "space:com.example.forum?authority=" ^ alice ^ "&skey=general&action=read");
  Printf.printf "1. scope     atproto %s\n" scope;

  (* 2. [pds_of_session] does this for a password session. Leave out
     [~transport] and [~resolver] to use the network. *)
  let pds =
    Space_xrpc.pds_with_bearer ~origin:"https://bob-pds.example" ~did:bob
      "access-token"
  in
  let registration = "a-random-secret-per-space" in
  let space =
    Space_xrpc.open_client ~transport:Pretend.transport
      ~resolver:Pretend.resolver
      ~notify:(fun _space ->
        Some
          {
            endpoint = "https://bobs-app.example/xrpc";
            token = registration;
          })
      pds forum
  in
  ignore (Space_xrpc.authorize space);
  print_endline "2. open      space credential held, notifications registered";

  (* 3. Bob's PDS is not trusted with Alice's data, and neither is the
     host that serves it: the client checks it against her key. *)
  let read () =
    Space_xrpc.get_record space ~repo:alice ~collection:post
      ~rkey:"3lbcq3p7ad22a"
  in
  let _cid, value = read () in
  Printf.printf "3. read      %S (MAC and CID verified)\n" (text value);

  (* 4. A changed record is an exception, never a value. *)
  Pretend.tamper := true;
  (match read () with
  | _ -> failwith "a changed record was accepted"
  | exception Space_sync.Verification_error _ ->
      print_endline "4. tampered  refused with Verification_error");
  Pretend.tamper := false;

  (* 5. The first MAC fails under the cached key. The client looks the
     key up again and retries once. *)
  Pretend.rotate_kem_key ();
  Pretend.log := [];
  let _cid, value = read () in
  Printf.printf "5. new key   %S after %d requests\n" (text value)
    (List.length !Pretend.log);

  (* 6. Copy the repo once and keep the head. *)
  let copy = Space_xrpc.repo_snapshot space ~repo:alice in
  Printf.printf "6. copy      %d record(s) at rev %s\n"
    (List.length copy.records) copy.head.rev;
  let held = Hashtbl.create 8 in
  List.iter
    (fun (r : Space_sync.record) ->
      Hashtbl.replace held (r.collection, r.rkey) r.cid)
    copy.records;

  (* Alice writes, and the space host calls the endpoint registered in
     step 2. The HTTP server is yours; the library parses the body.
     A notification is only a hint, so check its token and pull. *)
  Pretend.write "3lbcq3p7ad22b" "Second post";
  let n =
    Space_xrpc.parse_notify_space_update
      (Pretend.notification ~token:registration)
  in
  if n.notify_token <> registration || n.notify_space <> forum then
    failwith "not a registration of ours";
  match n.update with
  | Writer (Repo_write { repo; repo_rev; _ }) when repo_rev > copy.head.rev -> (
      match
        Space_xrpc.pull_repo space ~repo ~head:copy.head
          ~lookup:(fun collection rkey ->
            Hashtbl.find_opt held (collection, rkey))
          ()
      with
      | Changes { changes; head; _ } ->
          List.iter
            (fun (c : Space_sync.change) ->
              Printf.printf "   notified  %S, now at rev %s\n"
                (Option.fold ~none:"(deleted)" ~some:text c.record)
                head.rev)
            changes
      | Snapshot _ | Empty -> failwith "expected an incremental update")
  | Writer (Repo_write _) -> print_endline "already have it"
  | Writer (Repo_removed _) -> print_endline "drop that repo's records"
  | Space_deleted -> print_endline "drop the space"
  | Registration_expired _ -> print_endline "authorize again to re-register"
  | Unknown_update _ -> ()
