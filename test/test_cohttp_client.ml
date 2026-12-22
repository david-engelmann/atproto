open OUnit2
open Atproto.Cohttp_client

let test_pairs_to_query_string _ =
  let qs =
    Cohttp_client.create_body_from_pairs
      [ ("did", "did:plc:abc"); ("limit", "10") ]
  in
  OUnit2.assert_equal ~printer:(fun x -> x) "did=did:plc:abc&limit=10" qs

let test_add_query_params _ =
  let qs = Cohttp_client.add_query_params "cids" [ "aaa"; "bbb" ] in
  OUnit2.assert_equal ~printer:(fun x -> x) "cids=aaa&cids=bbb" qs

let test_cohttp_client_get_optional _ =
  Public_live.skip_unless_public ();
  try
    let body = Lwt_main.run (Cohttp_client.get_host "example.com" 80) in
    OUnit2.assert_bool "example.com body is empty" (body <> "")
  with exn ->
    Public_live.skip_on_host_error "optional HTTP smoke test skipped: " exn

(* Lwt handles SIGCHLD, which can interrupt this wait (seen on macOS). *)
let rec reap pid =
  try ignore (Unix.waitpid [] pid)
  with Unix.Unix_error (Unix.EINTR, _, _) -> reap pid

(* A local server in a child process. Answers one request per element of
   [answers], each a function of the request text. *)
let with_server answers f =
  Public_live.skip_unless_local_server ();
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen sock 8;
  let base =
    match Unix.getsockname sock with
    | Unix.ADDR_INET (_, port) -> Printf.sprintf "http://127.0.0.1:%d" port
    | _ -> assert false
  in
  match Unix.fork () with
  | 0 ->
      List.iter
        (fun answer ->
          let c, _ = Unix.accept sock in
          let buf = Bytes.create 65536 in
          let n = Unix.read c buf 0 (Bytes.length buf) in
          let status, header, body = answer (Bytes.sub_string buf 0 n) in
          let resp =
            Printf.sprintf
              "HTTP/1.1 %d X\r\n\
               %sContent-Length: %d\r\n\
               Connection: close\r\n\
               \r\n\
               %s"
              status header (String.length body) body
          in
          ignore (Unix.write_substring c resp 0 (String.length resp));
          Unix.close c)
        answers;
      Unix._exit 0
  | pid ->
      Unix.close sock;
      Fun.protect
        ~finally:(fun () ->
          (try Unix.kill pid Sys.sigkill with Unix.Unix_error _ -> ());
          reap pid)
        (fun () -> f base)

let redirect_to url _ = (302, "Location: " ^ url ^ "\r\n", "Redirecting")

(* Whether the request carried the token. *)
let saw_token request =
  let lower = String.lowercase_ascii request in
  let has =
    List.exists
      (fun line -> String.starts_with ~prefix:"authorization:" line)
      (String.split_on_char '\n' lower)
  in
  (200, "", if has then "token" else "no token")

let test_redirects _ =
  let headers =
    Cohttp_client.create_headers_from_pairs [ ("Authorization", "Bearer t") ]
  in
  let get url = Lwt_main.run (Cohttp_client.get_ok url headers) in
  let equal = OUnit2.assert_equal ~printer:Fun.id in
  with_server [ saw_token ] (fun storage ->
      with_server
        [ redirect_to (storage ^ "/blob?a=1&b=x%2Fy") ]
        (fun pds -> equal "no token" (get (pds ^ "/xrpc/getBlob"))));
  with_server
    [ redirect_to "/moved"; saw_token ]
    (fun pds -> equal "token" (get (pds ^ "/xrpc/getBlob")));
  (* The next host gets the same path and query: storage URLs are signed.
     [Uri] may write an escape such as %2F as a plain character. *)
  with_server
    [ (fun request -> (200, "", List.hd (String.split_on_char '\r' request))) ]
    (fun storage ->
      with_server
        [ redirect_to (storage ^ "/b%3Ac?X-Sig=a%2Fb%3B%20c%22") ]
        (fun pds ->
          equal "GET /b:c?X-Sig=a/b; c\" HTTP/1.1" (Uri.pct_decode (get pds))));
  (* A loop ends: six requests, then the last redirect is the answer. *)
  with_server
    (List.init 6 (fun _ -> redirect_to "/again"))
    (fun pds -> equal "Redirecting" (get pds))

(* A server that accepts the connection and never answers. *)
let test_timeout _ =
  Public_live.skip_unless_local_server ();
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  let before = !Cohttp_client.timeout in
  Fun.protect
    ~finally:(fun () ->
      Cohttp_client.timeout := before;
      Unix.close sock)
    (fun () ->
      Unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
      Unix.listen sock 8;
      let port =
        match Unix.getsockname sock with
        | Unix.ADDR_INET (_, port) -> port
        | _ -> assert false
      in
      let url = Printf.sprintf "http://127.0.0.1:%d/xrpc/x" port in
      let headers = Cohttp_client.create_headers_from_pairs [] in
      Cohttp_client.timeout := Some 0.2;
      let times_out what request =
        match Lwt_main.run (request ()) with
        | _ -> OUnit2.assert_failure (what ^ " should time out")
        | exception Cohttp_client.Timeout u ->
            OUnit2.assert_equal ~printer:Fun.id url u
      in
      times_out "GET" (fun () ->
          Cohttp_client.get_with_status (url ^ "?token=secret") headers);
      times_out "POST" (fun () ->
          Cohttp_client.post_with_status url "{}" headers))

let suite =
  "cohttp_client"
  >::: [
         "test_pairs_to_query_string" >:: test_pairs_to_query_string;
         "test_add_query_params" >:: test_add_query_params;
         "test_redirects" >:: test_redirects;
         "test_timeout" >:: test_timeout;
         "test_cohttp_client_get_optional" >:: test_cohttp_client_get_optional;
       ]

let () = run_test_tt_main suite
