(** TLS client setup shared by {!Websocket} and {!Http_client}: the server
    must present a certificate that the system trusts, for the host asked
    for. The Cohttp transport does the same through conduit. *)
module Tls_client = struct
  exception Certificate_error of string * string
  (** The server's certificate was refused: [(host, reason)]. *)

  let () =
    Printexc.register_printer (function
      | Certificate_error (host, reason) ->
          Some
            (Printf.sprintf "TLS: the certificate of %s was refused: %s" host
               reason)
      | _ -> None)

  (** A client context. OpenSSL's default certificate store is used, which
      [SSL_CERT_FILE] and [SSL_CERT_DIR] replace. *)
  let context ~verify () =
    let ctx = Ssl.create_context Ssl.TLSv1_2 Ssl.Client_context in
    if verify then (
      ignore (Ssl.set_default_verify_paths ctx : bool);
      Ssl.set_verify ctx [ Ssl.Verify_peer ] None);
    ctx

  (** Name [host] in the handshake and, with [verify], require a certificate
      for it. *)
  let expect_host ~verify ssl host =
    match Unix.inet_addr_of_string host with
    | _ -> if verify then Ssl.set_ip ssl host
    | exception Failure _ ->
        Ssl.set_client_SNI_hostname ssl host;
        if verify then (
          Ssl.set_hostflags ssl [ Ssl.No_partial_wildcards ];
          Ssl.set_host ssl host)

  (** What a failed handshake should raise: {!Certificate_error} if the
      certificate was the reason, otherwise [exn]. *)
  let handshake_error ssl host exn =
    match Ssl.get_verify_result ssl with
    | 0 -> exn
    | code -> Certificate_error (host, Ssl.get_verify_error_string code)
    | exception _ -> exn
end
