open OUnit2
open Atproto.Error
open Atproto.Cohttp_client
open Atproto.Client
open Atproto.Auth
open Atproto.Session
open Atproto.Base64url
open Atproto.Repo
open Atproto.Sync
open Atproto.Video

let test_parse_rate_limit _ =
  let json =
    Yojson.Safe.from_string
      {|{"error":"RateLimitExceeded","message":"Rate Limit Exceeded"}|}
  in
  match Error.parse_error json with
  | `RateLimitExceeded e ->
      OUnit2.assert_equal ~printer:(fun x -> x) "Rate Limit Exceeded" e.message
  | `Xrpc _ -> OUnit2.assert_failure "expected RateLimitExceeded"

let test_of_body_ok _ =
  match Error.of_body {|{"did":"did:plc:abc"}|} with
  | None -> ()
  | Some _ -> OUnit2.assert_failure "did not expect an error object"

let test_of_body_error _ =
  match
    Error.of_body
      {|{"error":"HandleNotFound","message":"Unable to resolve handle"}|}
  with
  | None -> OUnit2.assert_failure "expected error object"
  | Some e -> OUnit2.assert_equal ~printer:(fun x -> x) "HandleNotFound" e.error

let test_to_string _ =
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "Nope: bad"
    (Error.to_string { error = "Nope"; message = "bad" })

let test_is_not_implemented _ =
  OUnit2.assert_bool "MethodNotImplemented"
    (Error.is_not_implemented
       { error = "MethodNotImplemented"; message = "nope" });
  OUnit2.assert_bool "MethodNotFound"
    (Error.is_not_implemented { error = "MethodNotFound"; message = "" });
  OUnit2.assert_bool "other"
    (not (Error.is_not_implemented { error = "HandleNotFound"; message = "" }));
  OUnit2.assert_bool "json"
    (Error.is_not_implemented_json
       (`Assoc [ ("error", `String "MethodNotImplemented") ]))

let test_is_not_served _ =
  OUnit2.assert_bool "search v2 flag-off"
    (Error.is_not_served
       { error = "InvalidRequest"; message = "Search v2 is not enabled" });
  OUnit2.assert_bool "json flag-off"
    (Error.is_not_served_json
       (`Assoc
         [
           ("error", `String "InvalidRequest");
           ("message", `String "Search v2 is not enabled");
         ]));
  OUnit2.assert_bool "unknown lexicon type"
    (Error.is_not_served
       {
         error = "InvalidRequest";
         message = "Unknown lexicon type: app.bsky.graph.referencelistoptout";
       });
  OUnit2.assert_bool "other InvalidRequest still an error"
    (not
       (Error.is_not_served
          { error = "InvalidRequest"; message = "bad query param" }))

let test_of_response _ =
  let e =
    Error.of_response ~status:401
      {|{"error":"ExpiredToken","message":"Token has expired"}|}
  in
  assert_equal ~printer:(fun x -> x) "ExpiredToken" e.error;
  assert_equal ~printer:(fun x -> x) "Token has expired" e.message;
  let e =
    Error.of_response ~status:403 "<html><head><title>403 Forbidden</title>"
  in
  assert_equal ~printer:(fun x -> x) "Forbidden" e.error;
  assert_equal ~printer:(fun x -> x) "" e.message;
  let e = Error.of_response ~status:502 "upstream down\n" in
  assert_equal ~printer:(fun x -> x) "UpstreamFailure" e.error;
  assert_equal ~printer:(fun x -> x) "upstream down" e.message;
  assert_equal
    ~printer:(fun x -> x)
    "InvalidRequest" (Error.of_response ~status:418 "").error

let test_check_response _ =
  Error.check_response ~status:200 {|{"error":"not an error on 2xx"}|};
  match Error.check_response ~status:429 {|{"error":"RateLimitExceeded"}|} with
  | () -> assert_failure "429 should raise"
  | exception Error.Xrpc_error (429, e) ->
      assert_equal ~printer:(fun x -> x) "RateLimitExceeded" e.error;
      assert_equal
        ~printer:(fun x -> x)
        "Xrpc_error(429, RateLimitExceeded)"
        (Printexc.to_string (Error.Xrpc_error (429, e)))

let test_to_json_roundtrip _ =
  let e = { Error.error = "InvalidRequest"; message = "bad cursor" } in
  assert_equal (Some e)
    (Error.of_body (Yojson.Safe.to_string (Error.to_json e)));
  assert_equal
    (Some { Error.error = "NotFound"; message = "" })
    (Error.of_body
       (Yojson.Safe.to_string
          (Error.to_json { Error.error = "NotFound"; message = "" })))

(* Reads the whole request. Closing a socket with unread bytes resets the
   connection, and the client may then lose the response. *)
let read_request c =
  let chunk = Bytes.create 65536 in
  let rec find_end s i =
    if i + 4 > String.length s then None
    else if String.sub s i 4 = "\r\n\r\n" then Some (i + 4)
    else find_end s (i + 1)
  in
  let content_length head =
    String.split_on_char '\n' (String.lowercase_ascii head)
    |> List.find_map (fun line ->
           match String.split_on_char ':' line with
           | [ "content-length"; n ] -> int_of_string_opt (String.trim n)
           | _ -> None)
    |> Option.value ~default:0
  in
  (* Cohttp sends POST bodies this way. *)
  let is_chunked head =
    String.split_on_char '\n' (String.lowercase_ascii head)
    |> List.exists (fun line ->
           match String.split_on_char ':' line with
           | [ "transfer-encoding"; v ] -> String.trim v = "chunked"
           | _ -> false)
  in
  let rec go got =
    let complete =
      match find_end got 0 with
      | Some body ->
          let head = String.sub got 0 body in
          if is_chunked head then
            String.length got > body && String.ends_with ~suffix:"0\r\n\r\n" got
          else String.length got - body >= content_length head
      | None -> false
    in
    if not complete then
      match Unix.read c chunk 0 (Bytes.length chunk) with
      | 0 -> ()
      | n -> go (got ^ Bytes.sub_string chunk 0 n)
  in
  go ""

(* Lwt handles SIGCHLD, which can interrupt this wait (seen on macOS). *)
let rec reap pid =
  try ignore (Unix.waitpid [] pid)
  with Unix.Unix_error (Unix.EINTR, _, _) -> reap pid

(* One-shot HTTP/1.1 server in a child process: answers each connection
   with the next canned [status, content-type, body]. *)
let with_http_server responses f =
  Public_live.skip_unless_local_server ();
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt sock Unix.SO_REUSEADDR true;
  Unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen sock 8;
  let port =
    match Unix.getsockname sock with
    | Unix.ADDR_INET (_, p) -> p
    | _ -> assert false
  in
  match Unix.fork () with
  | 0 ->
      List.iter
        (fun (status, ctype, body) ->
          let c, _ = Unix.accept sock in
          read_request c;
          let resp =
            Printf.sprintf
              "HTTP/1.1 %d X\r\n\
               Content-Type: %s\r\n\
               Content-Length: %d\r\n\
               Connection: close\r\n\
               \r\n\
               %s"
              status ctype (String.length body) body
          in
          ignore (Unix.write_substring c resp 0 (String.length resp));
          Unix.close c)
        responses;
      Unix._exit 0
  | pid ->
      Unix.close sock;
      Fun.protect
        ~finally:(fun () ->
          (try Unix.kill pid Sys.sigkill with Unix.Unix_error _ -> ());
          reap pid)
        (fun () -> f (Printf.sprintf "http://127.0.0.1:%d/xrpc/" port))

(* The Client helpers every typed wrapper uses: HTTP errors raise
   [Xrpc_error] instead of reaching a parser as an empty result. *)
let test_client_raises_on_http_error _ =
  let json = "application/json" in
  with_http_server
    [
      (200, json, {|{"uri":"at://x","versions":[]}|});
      (401, json, {|{"error":"ExpiredToken","message":"Token has expired"}|});
      (403, "text/html", "<html><body>403 Forbidden</body></html>");
    ]
    (fun base ->
      let headers = Cohttp_client.create_headers_from_pairs [] in
      let get nsid =
        Lwt_main.run (Cohttp_client.get_with_status (base ^ nsid) headers)
        |> Client.body_if_ok |> Client.json_of_body
      in
      let post nsid =
        Lwt_main.run (Cohttp_client.post_with_status (base ^ nsid) "{}" headers)
        |> Client.body_if_ok |> Client.json_of_body
      in
      assert_equal
        ~printer:(fun x -> x)
        "at://x"
        (Client.string_member (get "app.bsky.feed.getPostVersions") "uri");
      (match get "app.bsky.feed.getTimeline" with
      | _ -> assert_failure "401 should raise"
      | exception Error.Xrpc_error (401, e) ->
          assert_equal ~printer:(fun x -> x) "ExpiredToken" e.error;
          assert_equal ~printer:(fun x -> x) "Token has expired" e.message);
      match post "app.bsky.feed.sendInteractions" with
      | _ -> assert_failure "403 should raise"
      | exception Error.Xrpc_error (403, e) ->
          assert_equal ~printer:(fun x -> x) "Forbidden" e.error)

(* createSession: a refused login raises [Xrpc_error] (not a JSON
   decoding error), and [~host] takes a full origin. *)
let test_create_session_host_and_errors _ =
  let json = "application/json" in
  let jwt claims =
    String.concat "."
      [
        Base64url.encode {|{"alg":"HS256","typ":"JWT"}|};
        Base64url.encode (Yojson.Safe.to_string claims);
        Base64url.encode "sig";
      ]
  in
  let access =
    jwt
      (`Assoc
        [
          ("scope", `String "com.atproto.access");
          ("sub", `String "did:plc:abc123xyz0001112223333");
          ("iat", `Int 1_700_000_000);
          ("exp", `Int 1_700_007_200);
        ])
  in
  let ok =
    Yojson.Safe.to_string
      (`Assoc
        [
          ("accessJwt", `String access);
          ("refreshJwt", `String access);
          ("handle", `String "alice.test");
          ("did", `String "did:plc:abc123xyz0001112223333");
        ])
  in
  with_http_server
    [
      ( 401,
        json,
        {|{"error":"AuthenticationRequired","message":"Invalid identifier or password"}|}
      );
      (200, json, ok);
    ]
    (fun base ->
      let origin =
        String.sub base 0 (String.length base - String.length "/xrpc/")
      in
      (match Session.create_session ~host:origin "alice.test" "wrong" with
      | _ -> assert_failure "401 should raise"
      | exception Error.Xrpc_error (401, e) ->
          assert_equal ~printer:Fun.id "AuthenticationRequired" e.error);
      let s = Session.create_session ~host:origin "alice.test" "right" in
      assert_equal ~printer:Fun.id origin s.atp_host;
      assert_equal ~printer:Fun.id "did:plc:abc123xyz0001112223333" s.auth.did)

(* Paths that do not go through Client (blob and CAR uploads, raw sync
   bytes, video uploads, refreshSession) raise [Xrpc_error] too, instead
   of handing an error body to a parser or back as data. *)
let test_raw_http_paths_raise _ =
  let json = "application/json" in
  let err status name =
    (status, json, Printf.sprintf {|{"error":"%s","message":"m"}|} name)
  in
  with_http_server
    [
      err 400 "BlobTooLarge";
      err 400 "InvalidRequest";
      err 400 "RepoNotFound";
      err 400 "BlockNotFound";
      err 400 "BlobNotFound";
      err 401 "ExpiredToken";
      err 400 "InvalidRequest";
      err 401 "AuthMissing";
    ]
    (fun base ->
      let origin =
        String.sub base 0 (String.length base - String.length "/xrpc/")
      in
      let did = "did:plc:abc123xyz0001112223333" in
      let s : Session.session =
        {
          username = "alice.test";
          password = "x";
          atp_host = origin;
          auth =
            {
              exp = 0;
              iat = 0;
              scope = "com.atproto.access";
              did;
              jti = None;
              token = "t";
              refresh_token = Some "r";
            };
          did_doc = None;
        }
      in
      let raises what status name f =
        match f () with
        | _ -> assert_failure (what ^ " should raise")
        | exception Error.Xrpc_error (st, e) ->
            assert_equal ~printer:string_of_int status st;
            assert_equal ~printer:Fun.id name e.error
      in
      raises "uploadBlob" 400 "BlobTooLarge" (fun () ->
          Repo.upload_blob s ~content_type:"image/png" "bytes");
      raises "importRepo" 400 "InvalidRequest" (fun () ->
          Repo.import_repo s "car");
      raises "getRepo" 400 "RepoNotFound" (fun () ->
          Sync.get_repo ~host:origin did);
      raises "getBlocks" 400 "BlockNotFound" (fun () ->
          Sync.get_blocks_bytes ~host:origin ~did ~cids:[ "bafy" ] ());
      raises "getBlob" 400 "BlobNotFound" (fun () ->
          Lwt_main.run (Sync.get_blob s did "bafy"));
      raises "refreshSession" 401 "ExpiredToken" (fun () ->
          Auth.refresh_auth_token_request "a" "r" "alice.test" did origin);
      raises "uploadVideo" 400 "InvalidRequest" (fun () ->
          Video.upload_video ~host:origin ~token:"t" ~did ~name:"v.mp4" "mp4");
      raises "uploadPart" 401 "AuthMissing" (fun () ->
          Video.upload_part ~host:origin ~token:"t" ~job_id:"j" ~part_number:1
            "part"))

(* uploadVideo answers a video it has already processed with an error
   status whose body still names the job; that is a job status, not an
   exception. *)
let test_video_already_exists_is_a_job _ =
  let body =
    {|{"error":"already_exists","message":"Video already processed","jobId":"j1","did":"did:plc:abc123xyz0001112223333","state":"JOB_STATE_COMPLETED"}|}
  in
  with_http_server
    [ (409, "application/json", body) ]
    (fun base ->
      let origin =
        String.sub base 0 (String.length base - String.length "/xrpc/")
      in
      let st =
        Video.upload_video ~host:origin ~token:"t"
          ~did:"did:plc:abc123xyz0001112223333" ~name:"v.mp4" "mp4"
      in
      assert_equal ~printer:Fun.id "j1" st.Video.job_id;
      assert_bool "already_exists" (Video.already_exists st))

let suite =
  "error"
  >::: [
         "test_parse_rate_limit" >:: test_parse_rate_limit;
         "test_of_body_ok" >:: test_of_body_ok;
         "test_of_body_error" >:: test_of_body_error;
         "test_to_string" >:: test_to_string;
         "test_is_not_implemented" >:: test_is_not_implemented;
         "test_is_not_served" >:: test_is_not_served;
         "test_of_response" >:: test_of_response;
         "test_check_response" >:: test_check_response;
         "test_to_json_roundtrip" >:: test_to_json_roundtrip;
         "test_client_raises_on_http_error" >:: test_client_raises_on_http_error;
         "test_raw_http_paths_raise" >:: test_raw_http_paths_raise;
         "test_video_already_exists_is_a_job"
         >:: test_video_already_exists_is_a_job;
         "test_create_session_host_and_errors"
         >:: test_create_session_host_and_errors;
       ]

let () = run_test_tt_main suite
