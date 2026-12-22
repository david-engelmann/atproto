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
  let blobs = Sync.list_blobs ~session:test_session ~limit:20 did in
  let file = Filename.temp_file "atproto" ".image" in
  Fun.protect
    ~finally:(fun () -> Sys.remove file)
    (fun () ->
      let is_image cid =
        Lwt_main.run (Sync.download_image test_session did cid file);
        (Unix.stat file).st_size > 0
      in
      skip_if
        (not (List.exists is_image blobs.cids))
        "the test account has no image among its first blobs")

let test_download_image_error _ =
  skip_if
    (not Auth.has_live_credentials)
    "ATP_AUTH not configured; live Bluesky test skipped";
  let test_session = create_test_session () |> Session.refresh_session_auth in
  match
    Lwt_main.run
      (Sync.download_image test_session test_session.auth.did
         "bafkreieva64qpnxs7zmwc6ezo7hatq4d22ot7wqlj4hi24zimjqzoye4wq"
         "unused")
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
