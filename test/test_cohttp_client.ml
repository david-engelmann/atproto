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

(* A server that accepts the connection and never answers. *)
let test_timeout _ =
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
         "test_timeout" >:: test_timeout;
         "test_cohttp_client_get_optional" >:: test_cohttp_client_get_optional;
       ]

let () = run_test_tt_main suite
