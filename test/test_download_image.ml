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
  match (Sync.list_blobs ~session:test_session ~limit:1 did).cids with
  | [] -> skip_if true "the test account has no blobs"
  | cid :: _ ->
      let file = Filename.temp_file "atproto" ".image" in
      Fun.protect
        ~finally:(fun () -> Sys.remove file)
        (fun () ->
          Lwt_main.run (Sync.download_image test_session did cid file);
          OUnit2.assert_bool "the image is empty" ((Unix.stat file).st_size > 0))

let suite = "suite" >::: [ "test_download_image" >:: test_download_image ]
let () = run_test_tt_main suite
