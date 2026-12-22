open OUnit2
open Atproto.Tls_client
open Atproto.Websocket
open Atproto.Http_client
open Atproto.Cohttp_client

(* A TLS server in a child process, with a certificate for localhost that
   nothing trusts. It answers every connection with a plain HTTP 400. *)
let with_tls_server f =
  Public_live.skip_unless_local_server ();
  Ssl.init ();
  let ctx = Ssl.create_context Ssl.TLSv1_2 Ssl.Server_context in
  Ssl.use_certificate ctx "fixtures/tls/cert.pem" "fixtures/tls/key.pem";
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen sock 8;
  let port =
    match Unix.getsockname sock with
    | Unix.ADDR_INET (_, port) -> port
    | _ -> assert false
  in
  match Unix.fork () with
  | 0 ->
      Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
      while true do
        let fd, _ = Unix.accept sock in
        (try
           let ssl = Ssl.embed_socket fd ctx in
           Ssl.accept ssl;
           let buf = Bytes.create 4096 in
           ignore (Ssl.read ssl buf 0 4096);
           let answer = "HTTP/1.1 400 Bad Request\r\n\r\n" in
           ignore (Ssl.write_substring ssl answer 0 (String.length answer));
           Ssl.shutdown ssl
         with _ -> ());
        Unix.close fd
      done;
      assert false
  | pid ->
      Unix.close sock;
      let rec reap () =
        try ignore (Unix.waitpid [] pid)
        with Unix.Unix_error (Unix.EINTR, _, _) -> reap ()
      in
      Fun.protect
        ~finally:(fun () ->
          (try Unix.kill pid Sys.sigkill with Unix.Unix_error _ -> ());
          reap ())
        (fun () -> f port)

(* OpenSSL takes its trusted certificates from this file. OUnit wants the
   environment as it was, so the name is set, to nothing, from the start. *)
let () = Unix.putenv "SSL_CERT_FILE" ""

let trusting file f =
  Unix.putenv "SSL_CERT_FILE" file;
  Fun.protect ~finally:(fun () -> Unix.putenv "SSL_CERT_FILE" "") f

let refused what f =
  match f () with
  | _ -> assert_failure (what ^ ": accepted")
  | exception Tls_client.Certificate_error _ -> ()

(* Past the TLS handshake, the server turns the request down. *)
let accepted what f =
  match f () with
  | _ -> assert_failure (what ^ ": the server should answer 400")
  | exception Websocket.Handshake_error (400, _) -> ()

let test_websocket _ =
  with_tls_server (fun port ->
      let connect ?tls_verify host () =
        Websocket.connect ?tls_verify (Printf.sprintf "wss://%s:%d/" host port)
      in
      refused "nobody trusts it" (connect "localhost");
      accepted "checks turned off" (connect ~tls_verify:false "localhost");
      trusting "fixtures/tls/cert.pem" (fun () ->
          accepted "trusted, right name" (connect "localhost");
          refused "trusted, another name" (connect "127.0.0.1")))

let test_http2 _ =
  with_tls_server (fun port ->
      let get host () =
        Http_client.run
          (Http_client.get (Printf.sprintf "https://%s:%d/" host port) ())
      in
      refused "nobody trusts it" (get "localhost");
      trusting "fixtures/tls/cert.pem" (fun () ->
          refused "trusted, another name" (get "127.0.0.1")))

(* Cohttp makes its own TLS setup. This holds it to the same rule. *)
let test_cohttp _ =
  with_tls_server (fun port ->
      let headers = Cohttp_client.create_headers_from_pairs [] in
      match
        Lwt_main.run
          (Cohttp_client.get_with_status
             (Printf.sprintf "https://localhost:%d/" port)
             headers)
      with
      | _ -> assert_failure "nobody trusts it: accepted"
      | exception Ssl.Connection_error _ -> ())

let suite =
  "tls"
  >::: [
         "test_websocket" >:: test_websocket;
         "test_http2" >:: test_http2;
         "test_cohttp" >:: test_cohttp;
       ]

let () = run_test_tt_main suite
