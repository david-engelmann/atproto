open Http_method
open Request
open Response
open Tls_client
open Lwt.Infix

(** HTTP/2 TLS client. Useful as an XRPC transport that keeps status
    and response headers (rate-limit, atproto-repo-rev) that the
    Cohttp helpers currently discard. Requires HTTPS + ALPN `h2`. *)
module Http_client = struct
  exception Error of string

  (** Default request timeout (15s). *)
  let default_timeout = 15.0

  (** Same User-Agent as [Request.user_agent]. *)
  let user_agent = Request.user_agent

  type parsed_url = {
    scheme : string;
    host : string;
    port : int;
    path : string;
  }

  let fail msg = raise (Error msg)

  (** Parse an [https://] URL for the HTTP/2 transport. *)
  let parse_url (url : string) : parsed_url =
    let uri = Uri.of_string url in
    let scheme =
      match Uri.scheme uri with
      | Some s -> String.lowercase_ascii s
      | None -> ""
    in
    if scheme <> "https" then
      fail "Http_client HTTP/2 transport requires an https URL";
    let host =
      match Uri.host uri with
      | Some h when h <> "" -> h
      | _ -> fail ("Http_client URL is missing a host: " ^ url)
    in
    let port = match Uri.port uri with Some p -> p | None -> 443 in
    let path =
      let p = Uri.path uri in
      let p = if p = "" then "/" else p in
      match Uri.verbatim_query uri with
      | Some q when q <> "" -> p ^ "?" ^ q
      | _ -> (
          match Uri.query uri with
          | [] -> p
          | qs -> p ^ "?" ^ Uri.encoded_of_query qs)
    in
    { scheme; host; port; path }

  let h2_meth = function
    | Http_method.Get -> `GET
    | Http_method.Post -> `POST
    | Http_method.Put -> `PUT
    | Http_method.Delete -> `DELETE
    | Http_method.Patch -> `Other "PATCH"

  let print_addr_info (addr_info : Unix.addr_info) : unit =
    match addr_info.Unix.ai_addr with
    | Unix.ADDR_INET (addr, port) ->
        Printf.printf "Address: %s, Port: %d\n"
          (Unix.string_of_inet_addr addr)
          port
    | _ -> Printf.printf "Unknown address format\n"

  let unpack_addr_info addr =
    match addr.Unix.ai_addr with
    | Unix.ADDR_UNIX _ -> None
    | ADDR_INET (addr, port) -> Some (addr, port)

  (** DNS lookup for [host]:[port] (HTTP/2 connect). *)
  let get_addr_info (host : string) (port : int) : Unix.addr_info list Lwt.t =
    Lwt_unix.getaddrinfo host (string_of_int port)
      [ Unix.AI_SOCKTYPE Unix.SOCK_STREAM ]

  let headers_to_list (h : H2.Headers.t) : (string * string) list =
    H2.Headers.to_list h
    |> List.filter (fun (k, _) ->
           match k with
           | ":status" | ":method" | ":path" | ":scheme" | ":authority" -> false
           | _ -> true)

  let request_headers ~host ~port (headers : (string * string) list) :
      H2.Headers.t =
    let authority =
      if port = 443 then host else Printf.sprintf "%s:%d" host port
    in
    let has_ua =
      List.exists
        (fun (k, _) -> String.lowercase_ascii k = "user-agent")
        headers
    in
    let pairs =
      (":authority", authority)
      :: (if has_ua then [] else [ ("user-agent", user_agent) ])
      @ List.filter
          (fun (k, _) ->
            let l = String.lowercase_ascii k in
            l <> ":authority" && l <> "host" && l <> "connection"
            && l <> "transfer-encoding")
          headers
    in
    H2.Headers.of_list pairs

  let error_message = function
    | `Malformed_response s -> "malformed HTTP/2 response: " ^ s
    | `Invalid_response_body_length _ -> "invalid HTTP/2 response body length"
    | `Exn exn -> Printexc.to_string exn
    | `Protocol_error (code, msg) ->
        Printf.sprintf "HTTP/2 protocol error %s: %s"
          (H2.Error_code.to_string code)
          msg

  let close_socket socket =
    Lwt.catch (fun () -> Lwt_unix.close socket) (fun _ -> Lwt.return_unit)

  let ssl_connect ~host socket =
    let ctx = Tls_client.context ~verify:true () in
    Ssl.set_context_alpn_protos ctx [ "h2" ];
    let uninit = Lwt_ssl.embed_uninitialized_socket socket ctx in
    let ssl = Lwt_ssl.ssl_socket_of_uninitialized_socket uninit in
    Tls_client.expect_host ~verify:true ssl host;
    Lwt.catch
      (fun () -> Lwt_ssl.ssl_perform_handshake uninit)
      (fun exn -> Lwt.fail (Tls_client.handshake_error ssl host exn))

  let exchange ~host ~port (req : Request.request) parsed socket :
      Response.response Lwt.t =
    let error_p, error_w = Lwt.wait () in
    let error_handler err =
      if Lwt.is_sleeping error_p then
        Lwt.wakeup_exn error_w (Error (error_message err))
    in
    ssl_connect ~host socket >>= fun ssl_socket ->
    H2_lwt_unix.Client.SSL.create_connection ~error_handler ssl_socket
    >>= fun connection ->
    let response_p, response_w = Lwt.wait () in
    let response_handler (response : H2.Response.t) body =
      let buf = Buffer.create 4096 in
      let rec read_response () =
        H2.Body.Reader.schedule_read body
          ~on_read:(fun bigstr ~off ~len ->
            Buffer.add_string buf (Bigstringaf.substring bigstr ~off ~len);
            read_response ())
          ~on_eof:(fun () ->
            if Lwt.is_sleeping response_p then
              let status = H2.Status.to_code response.H2.Response.status in
              Lwt.wakeup_later response_w
                (Response.of_string ~status_code:status
                   ~headers:(headers_to_list response.H2.Response.headers)
                   (Buffer.contents buf)))
      in
      read_response ()
    in
    let h2_req =
      H2.Request.create (h2_meth req.method_) parsed.path ~scheme:"https"
        ~headers:(request_headers ~host ~port req.headers)
    in
    let writer =
      H2_lwt_unix.Client.SSL.request connection h2_req ~error_handler
        ~response_handler
    in
    (match req.body with
    | Some data when data <> "" -> H2.Body.Writer.write_string writer data
    | _ -> ());
    H2.Body.Writer.close writer;
    (* Do not wait on HTTP/2 GOAWAY — persistent connections never shut down
       promptly and would block Lwt_main.run. *)
    let _ = connection in
    Lwt.pick [ response_p; error_p ]

  let perform (req : Request.request) : Response.response Lwt.t =
    let parsed = parse_url req.url in
    get_addr_info parsed.host parsed.port >>= fun addrs ->
    (* A name can have several addresses, and the first may be out of reach
       (IPv6 on a network without it). *)
    let rec connect = function
      | [] -> Lwt.fail (Error ("DNS lookup failed for " ^ parsed.host))
      | (addr : Unix.addr_info) :: rest ->
          let socket = Lwt_unix.socket addr.ai_family Unix.SOCK_STREAM 0 in
          Lwt.catch
            (fun () ->
              Lwt_unix.connect socket addr.ai_addr >|= fun () -> socket)
            (fun exn ->
              close_socket socket >>= fun () ->
              match (exn, rest) with
              | Unix.Unix_error _, _ :: _ -> connect rest
              | _ -> Lwt.fail exn)
    in
    connect addrs >>= fun socket ->
    Lwt.finalize
      (fun () -> exchange ~host:parsed.host ~port:parsed.port req parsed socket)
      (fun () -> close_socket socket)

  (** Send [req] over HTTP/2 TLS (HTTPS + ALPN [h2]). *)
  let request ?(timeout = default_timeout) (req : Request.request) :
      Response.response Lwt.t =
    Lwt.catch
      (fun () -> Lwt_unix.with_timeout timeout (fun () -> perform req))
      (function
        | Lwt_unix.Timeout -> Lwt.fail (Error "HTTP/2 request timed out")
        | exn -> Lwt.fail exn)

  (** HTTP/2 GET [url]. *)
  let get url ?(headers = []) ?timeout () : Response.response Lwt.t =
    request ?timeout (Request.get url ~headers ())

  (** HTTP/2 POST [url] with optional [body]. *)
  let post url ?(headers = []) ?body ?timeout () : Response.response Lwt.t =
    request ?timeout (Request.post url ~headers ?body ())

  (** HTTP/2 PUT [url] with optional [body]. *)
  let put url ?(headers = []) ?body ?timeout () : Response.response Lwt.t =
    request ?timeout (Request.put url ~headers ?body ())

  (** HTTP/2 DELETE [url]. *)
  let delete url ?(headers = []) ?body ?timeout () : Response.response Lwt.t =
    request ?timeout (Request.delete url ~headers ?body ())

  (** HTTP/2 PATCH [url] with optional [body]. *)
  let patch url ?(headers = []) ?body ?timeout () : Response.response Lwt.t =
    request ?timeout
      (Request.create ~method_:Http_method.Patch ~url ~headers ?body ())

  (** HTTP/2 GET [https://host[:port]/]. *)
  let get_host (host : string) (port : int) : Response.response Lwt.t =
    let url =
      if port = 443 then Printf.sprintf "https://%s/" host
      else Printf.sprintf "https://%s:%d/" host port
    in
    get url ()

  let encode_query_pair (k, v) =
    Uri.pct_encode ~component:`Query_key k
    ^ "="
    ^ Uri.pct_encode ~component:`Query_value v

  (** [https://host/xrpc/nsid] with optional query pairs. *)
  let xrpc_url ~host ?(port = 443) nsid ?(query = []) () : string =
    let base =
      if port = 443 then Printf.sprintf "https://%s/xrpc/%s" host nsid
      else Printf.sprintf "https://%s:%d/xrpc/%s" host port nsid
    in
    match query with
    | [] -> base
    | qs -> base ^ "?" ^ String.concat "&" (List.map encode_query_pair qs)

  (** HTTP/2 GET for XRPC [nsid] on [host]. *)
  let xrpc_get ~host ?port ~nsid ?(query = []) ?(headers = []) ?timeout () :
      Response.response Lwt.t =
    get (xrpc_url ~host ?port nsid ~query ()) ~headers ?timeout ()

  (** HTTP/2 POST for XRPC [nsid] on [host] (JSON content-type default). *)
  let xrpc_post ~host ?port ~nsid ?(headers = []) ?body ?timeout () :
      Response.response Lwt.t =
    let hdrs =
      if
        List.exists
          (fun (k, _) -> String.lowercase_ascii k = "content-type")
          headers
      then headers
      else ("content-type", "application/json") :: headers
    in
    post (xrpc_url ~host ?port nsid ()) ~headers:hdrs ?body ?timeout ()

  let json_headers headers =
    if
      List.exists
        (fun (k, _) -> String.lowercase_ascii k = "content-type")
        headers
    then headers
    else ("content-type", "application/json") :: headers

  (** HTTP/2 PUT for XRPC [nsid] on [host] (JSON content-type default). *)
  let xrpc_put ~host ?port ~nsid ?(headers = []) ?body ?timeout () :
      Response.response Lwt.t =
    put
      (xrpc_url ~host ?port nsid ())
      ~headers:(json_headers headers) ?body ?timeout ()

  (** HTTP/2 DELETE for XRPC [nsid] on [host]. *)
  let xrpc_delete ~host ?port ~nsid ?(headers = []) ?body ?timeout () :
      Response.response Lwt.t =
    delete (xrpc_url ~host ?port nsid ()) ~headers ?body ?timeout ()

  (** HTTP/2 PATCH for XRPC [nsid] on [host] (JSON content-type default). *)
  let xrpc_patch ~host ?port ~nsid ?(headers = []) ?body ?timeout () :
      Response.response Lwt.t =
    patch
      (xrpc_url ~host ?port nsid ())
      ~headers:(json_headers headers) ?body ?timeout ()

  (** [Lwt_main.run t] — block on an HTTP/2 request. *)
  let run (t : 'a Lwt.t) : 'a = Lwt_main.run t
end
