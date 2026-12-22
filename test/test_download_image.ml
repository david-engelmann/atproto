open OUnit2
open Atproto.Session
open Atproto.Auth
open Atproto.Sync

let create_test_session _ =
  let username, password = Auth.username_and_password_from_env in
  Session.create_session username password

let test_download_image _ =
  skip_if
    (not Auth.has_live_credentials)
    "ATP_AUTH not configured; live Bluesky test skipped";
  let test_session = create_test_session () |> Session.refresh_session_auth in
  let did = test_session.auth.did in
  (* An image that the CI account owns. *)
  let cid = "bafkreieva64qpnxs7zmwc6ezo7hatq4d22ot7wqlj4hi24zimjqzoye4wq" in
  skip_if
    (did <> "did:plc:xov3uvxfd4to6ev3ak5g5uxk")
    "the image belongs to the CI account";
  let blob = Lwt_main.run (Sync.get_blob test_session did cid) in
  OUnit2.assert_equal ~printer:Fun.id cid
    Atproto.Cid.Cid.(to_string (of_blob blob));
  let file = Filename.temp_file "atproto" ".image" in
  Fun.protect
    ~finally:(fun () -> Sys.remove file)
    (fun () ->
      Lwt_main.run (Sync.download_image test_session did cid file);
      OUnit2.assert_equal ~printer:string_of_int (String.length blob)
        (Unix.stat file).st_size)

(* The CID of a blob that nobody uploaded. *)
let test_download_image_error _ =
  skip_if
    (not Auth.has_live_credentials)
    "ATP_AUTH not configured; live Bluesky test skipped";
  let test_session = create_test_session () |> Session.refresh_session_auth in
  match
    Lwt_main.run
      (Sync.download_image test_session test_session.auth.did
         "bafkreigkg4ckucyg6wkuy6poqn72ufjnqtllfvbihdygg6qv5wudg7n5zy" "unused")
  with
  | () -> OUnit2.assert_failure "a missing blob should raise"
  | exception Atproto.Error.Error.Xrpc_error (400, _) -> ()

let suite =
  "suite"
  >::: [
         "test_download_image" >:: test_download_image;
         "test_download_image_error" >:: test_download_image_error;
       ]

let () = run_test_tt_main suite
