(* Offline sketch: wire an AT Protocol Spaces client (permissioned
   data, bluesky-social/atproto#6031, experimental). This is a client:
   it does not run a PDS, a space host, or a notification endpoint.
   No network is used here; nothing below sends a request.

   After an OAuth browser login (or a password session):

     1. Ask for a [space:] scope. [Oauth_scope.Space.scope_needed_for]
        names the narrowest one for an operation.
     2. [Space_xrpc.pds_of_session] (or [pds_with_bearer ~did]) is the
        user's PDS: space management and writes go there.
     3. [Space_xrpc.open_client] reads a space as that user: their own
        repo through the session, other members' repos and the writer
        set with a space credential minted from a delegation token.
        [open_reader] does the same without a user (public spaces).
     4. [writers] / [pull_repo] / [all_records] sync the space;
        reads of other repos are MAC-verified (Space_mac) and retried
        once with the author's KEM key re-resolved.
     5. A syncer that registers [~notify] serves [notifySpaceUpdate]
        and [confirmRegistration]; [parse_notify_space_update] and
        [confirm_registration_response] handle those bodies.
*)

open Atproto.Space_xrpc
open Atproto.Oauth_scope

let alice = "did:plc:abc123xyz0001112223333"
let forum = "at:space/" ^ alice ^ "/com.example.forum/general"

let () =
  (* 1. The scope to request for reading the forum. *)
  let target = Oauth_scope.Space.target_of_ref forum in
  let scope =
    Oauth_scope.Space.scope_needed_for target Oauth_scope.Space.Read
  in
  assert (
    scope
    = "space:com.example.forum?authority=did:plc:abc123xyz0001112223333&skey=general&action=read");
  (* 2. The user's PDS. A real app passes the session's access token. *)
  let pds =
    Space_xrpc.pds_with_bearer ~origin:"https://pds.example" ~did:alice
      "access-token"
  in
  (* 3. A client for the space; no request until a method needs one. *)
  let space = Space_xrpc.open_client pds forum in
  assert (Space_xrpc.reader_space space = forum);
  (* Writes go through the session. *)
  let body =
    Space_xrpc.create_record_body ~space:forum ~repo:alice
      ~collection:"com.example.forum.post"
      ~record:(`Assoc [ ("text", `String "hello") ])
      ()
  in
  assert (Yojson.Safe.Util.member "repo" body = `String alice);
  (* 5. A notification a syncer's endpoint receives. *)
  let n =
    Space_xrpc.parse_notify_space_update
      (`Assoc
        [
          ("space", `String forum);
          ("token", `String "registration-token");
          ( "update",
            `Assoc
              [
                ( "$type",
                  `String "com.atproto.space.notifySpaceUpdate#spaceDeleted" );
              ] );
        ])
  in
  assert (n.update = Space_xrpc.Space_deleted);
  print_endline "spaces_client: Spaces client wiring sketch ok"
