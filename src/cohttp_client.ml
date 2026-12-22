open Cohttp
open Cohttp_lwt_unix

(** Cohttp Lwt helpers shared by session, identity, and XRPC clients. *)
module Cohttp_client = struct
  exception Timeout of string
  (** The request took longer than {!timeout}. Carries the URL without its
      query. *)

  (** Seconds a request may take, from connecting to the last byte of the
      response. [None], the default, waits for as long as the server does.
      The first value comes from [ATP_HTTP_TIMEOUT]. Applies to every
      XRPC call that goes through this module (not to the firehose,
      Jetstream, or {!Http_client}, which has its own). Leave room for
      large downloads and uploads. *)
  let timeout : float option ref =
    ref
      (match
         Option.bind (Sys.getenv_opt "ATP_HTTP_TIMEOUT") (fun s ->
             float_of_string_opt (String.trim s))
       with
      | Some seconds when seconds > 0. -> Some seconds
      | _ -> None)

  (** Run a request to [url] within {!timeout}. *)
  let limited (url : string) (request : unit -> 'a Lwt.t) : 'a Lwt.t =
    match !timeout with
    | None -> request ()
    | Some seconds ->
        Lwt.catch
          (fun () -> Lwt_unix.with_timeout seconds request)
          (function
            | Lwt_unix.Timeout ->
                Lwt.fail (Timeout (List.hd (String.split_on_char '?' url)))
            | exn -> Lwt.fail exn)

  (** GET [url] and return the response body (prints status/headers). *)
  let get_body url =
    let open Lwt.Infix in
    limited url @@ fun () ->
    Cohttp_lwt_unix.Client.get (Uri.of_string url) >>= fun (resp, body) ->
    let code = resp |> Response.status |> Code.code_of_status in
    Printf.printf "Response code: %d\n" code;
    Printf.printf "Headers: %s\n" (resp |> Response.headers |> Header.to_string);
    body |> Cohttp_lwt.Body.to_string >|= fun body ->
    Printf.printf "Body of length: %d\n" (String.length body);
    body

  (** GET [http://host:port] via [get_body]. *)
  let get_host (host : string) (port : int) : string Lwt.t =
    let url = Printf.sprintf "http://%s:%d" host port in
    get_body url

  let add_pair_to_header h setting_pair =
    match setting_pair with setting, value -> Header.add h setting value

  let rec add_pairs_to_header h (header_settings : (string * string) list) =
    match header_settings with
    | [] -> h
    | hd :: res ->
        let h = add_pair_to_header h hd in
        add_pairs_to_header h res

  (** Percent-encode [k=v] pairs as a query string. *)
  let pairs_to_query_string params =
    let kv_to_string (k, v) = Uri.pct_encode k ^ "=" ^ Uri.pct_encode v in
    String.concat "&" (List.map kv_to_string params)

  (*
  let pairs_with_array_value_to_query_string params =
    let kv_to_string (k, vs) =
      let json_vs = `List (List.map (fun v -> `String v) vs) in
      Uri.pct_encode k ^ "=" ^ (Yojson.Safe.to_string json_vs)
    in
    String.concat "&" (List.map kv_to_string params)
  *)

  (** JSON object whose values are string arrays (for POST bodies). *)
  let create_body_from_pairs_with_array_value pairs =
    `Assoc
      (List.map
         (fun (key, values) ->
           (key, `List (List.map (fun value -> `String value) values)))
         pairs)
    |> Yojson.to_string

  (** Cohttp [Header.t] from [setting, value] pairs. *)
  let create_headers_from_pairs (header_settings : (string * string) list) =
    match header_settings with
    | [] -> Header.init ()
    | hd :: res ->
        let headers = Header.init () in
        let headers = add_pair_to_header headers hd in
        add_pairs_to_header headers res

  (** Query string from [k, v] pairs; empty list is [""]. *)
  let create_body_from_pairs (data : (string * string) list) =
    match data with [] -> "" | _ -> pairs_to_query_string data

  (** Add each [key=value] query parameter to [url]. *)
  let add_query_params_to_url url key values =
    List.fold_left
      (fun url value -> Uri.add_query_param' url (key, value))
      url values

  (** [key=v1&key=v2&...] without percent-encoding. *)
  let add_query_params key values =
    List.map (fun value -> key ^ "=" ^ value) values |> String.concat "&"

  (*
  let create_body_from_pairs_with_array_value (data : (string * string list) list) =
    match data with
    | [] -> ""
    | _ -> pairs_with_array_value_to_query_string data
  *)

  (** [Content-Type: application/json] header pair. *)
  let application_json_setting_tuple : string * string =
    ("Content-Type", "application/json")

  (** POST JSON [data] to [url]. *)
  let post_data (url : string) data =
    let open Lwt.Infix in
    limited url @@ fun () ->
    let headers =
      Header.init () |> fun h -> Header.add h "Content-Type" "application/json"
    in
    let body = Cohttp_lwt.Body.of_string data in
    Cohttp_lwt_unix.Client.post ~headers ~body (Uri.of_string url)
    >>= fun (_, body) ->
    (*let _ = resp |> Response.status |> Code.code_of_status in*)
    (*Printf.printf "Response Code: %d\n" code;*)
    (*Printf.printf "Headers: %s\n" (resp |> Response.headers |> Header.to_string);*)
    body |> Cohttp_lwt.Body.to_string >|= fun body ->
    (*Printf.printf "Body of length: %d\n" (String.length body);*)
    body

  (** POST [data] to [url] with [headers]. *)
  let post_data_with_headers (url : string) data headers =
    let open Lwt.Infix in
    limited url @@ fun () ->
    let body = Cohttp_lwt.Body.of_string data in
    Cohttp_lwt_unix.Client.post ~headers ~body (Uri.of_string url)
    >>= fun (_, body) ->
    (*let _ = resp |> Response.status |> Code.code_of_status in*)
    (*Printf.printf "Response Code: %d\n" code;*)
    (*Printf.printf "Headers: %s\n" (resp |> Response.headers |> Header.to_string);*)
    body |> Cohttp_lwt.Body.to_string >|= fun body ->
    (*Printf.printf "Body of length: %d\n" (String.length body);*)
    body

  (** GET [url?body] with [headers]; return the body string. *)
  let get_request_with_body_and_headers (url : string) body headers =
    let open Lwt.Infix in
    limited url @@ fun () ->
    let url_with_body = url ^ "?" ^ body in
    Cohttp_lwt_unix.Client.get ~headers (Uri.of_string url_with_body)
    >>= fun (_, body) ->
    (*let _ = resp |> Response.status |> Code.code_of_status in*)
    (*Printf.printf "Response Code: %d\n" code;*)
    (*Printf.printf "Headers: %s\n" (resp |> Response.headers |> Header.to_string);*)
    body |> Cohttp_lwt.Body.to_string >|= fun body ->
    (*Printf.printf "Body of length: %d\n" (String.length body);*)
    body

  (** GET [url?body] with [headers]; concatenate the body as bytes. *)
  let get_bytes_request_with_body_and_headers (url : string) body headers =
    let open Lwt.Infix in
    limited url @@ fun () ->
    let url_with_body = url ^ "?" ^ body in
    Cohttp_lwt_unix.Client.get ~headers (Uri.of_string url_with_body)
    >>= fun (_, body) ->
    body |> Cohttp_lwt.Body.to_stream |> Lwt_stream.to_list >|= fun blob_list ->
    String.concat "" blob_list

  (** GET [url] with [headers]; return the body string. *)
  let get_request_with_headers (url : string) headers =
    let open Lwt.Infix in
    limited url @@ fun () ->
    Cohttp_lwt_unix.Client.get ~headers (Uri.of_string url) >>= fun (_, body) ->
    (*let _ = resp |> Response.status |> Code.code_of_status in*)
    (*Printf.printf "Response Code: %d\n" code;*)
    (*Printf.printf "Headers: %s\n" (resp |> Response.headers |> Header.to_string);*)
    body |> Cohttp_lwt.Body.to_string >|= fun body ->
    (*Printf.printf "Body of length: %d\n" (String.length body);*)
    body

  (** GET [url] with [headers]; return [(status, body)]. *)
  let get_with_status (url : string) headers : (int * string) Lwt.t =
    let open Lwt.Infix in
    limited url @@ fun () ->
    Cohttp_lwt_unix.Client.get ~headers (Uri.of_string url)
    >>= fun (resp, body) ->
    let code = resp |> Response.status |> Code.code_of_status in
    body |> Cohttp_lwt.Body.to_string >|= fun body -> (code, body)

  (** POST [data] to [url] with [headers]; return [(status, body)]. *)
  let post_with_status (url : string) data headers : (int * string) Lwt.t =
    let open Lwt.Infix in
    limited url @@ fun () ->
    let body = Cohttp_lwt.Body.of_string data in
    Cohttp_lwt_unix.Client.post ~headers ~body (Uri.of_string url)
    >>= fun (resp, body) ->
    let code = resp |> Response.status |> Code.code_of_status in
    body |> Cohttp_lwt.Body.to_string >|= fun body -> (code, body)

  let same_origin a b =
    let port uri =
      match (Uri.port uri, Uri.scheme uri) with
      | Some p, _ -> p
      | None, Some "http" -> 80
      | None, _ -> 443
    in
    Uri.scheme a = Uri.scheme b && Uri.host a = Uri.host b && port a = port b

  (** GET [url] with [headers], following up to five redirects; return
      [(status, response headers, body)]. A PDS answers
      [com.atproto.sync.getBlob] with a redirect to its blob storage.

      [Authorization], [DPoP], and [Cookie] are dropped as soon as a
      redirect leaves the origin, so a token never reaches another host. A
      redirect from https to anything else is not followed. *)
  let get_following (url : string) headers :
      (int * (string * string) list * string) Lwt.t =
    let open Lwt.Infix in
    limited url @@ fun () ->
    let rec go left headers uri =
      Cohttp_lwt_unix.Client.get ~headers uri >>= fun (resp, body) ->
      let status = resp |> Response.status |> Code.code_of_status in
      let target =
        match (status, Header.get (Response.headers resp) "location") with
        | (301 | 302 | 303 | 307 | 308), Some location when left > 0 -> (
            let next = Uri.resolve "" uri (Uri.of_string location) in
            match (Uri.scheme uri, Uri.scheme next) with
            | _, Some "https" | Some "http", Some "http" -> Some next
            | _ -> None)
        | _ -> None
      in
      match target with
      | None ->
          Cohttp_lwt.Body.to_string body >|= fun body ->
          (status, Header.to_list (Response.headers resp), body)
      | Some next ->
          let headers =
            if same_origin uri next then headers
            else
              List.fold_left Header.remove headers
                [ "authorization"; "dpop"; "cookie" ]
          in
          Cohttp_lwt.Body.drain_body body >>= fun () ->
          go (left - 1) headers next
    in
    go 5 headers (Uri.of_string url)

  (** GET [url] with [headers], following redirects as {!get_following}
      does, and return the body. Raises [Error.Error.Xrpc_error] on HTTP
      status 400 or above. *)
  let get_ok (url : string) headers : string Lwt.t =
    Lwt.map
      (fun (status, _, body) ->
        Error.Error.check_response ~status body;
        body)
      (get_following url headers)

  (** POST [data] to [url] with [headers] and return the body. Raises
      [Error.Error.Xrpc_error] on HTTP status 400 or above. *)
  let post_ok (url : string) data headers : string Lwt.t =
    Lwt.map
      (fun (status, body) ->
        Error.Error.check_response ~status body;
        body)
      (post_with_status url data headers)

  (** POST to [url] with [headers] and no body; return the body string. *)
  let post_request_with_headers (url : string) headers =
    let open Lwt.Infix in
    limited url @@ fun () ->
    Cohttp_lwt_unix.Client.post ~headers (Uri.of_string url)
    >>= fun (_, body) ->
    (*let _ = resp |> Response.status |> Code.code_of_status in*)
    (*Printf.printf "Response Code: %d\n" code;*)
    (*Printf.printf "Headers: %s\n" (resp |> Response.headers |> Header.to_string);*)
    body |> Cohttp_lwt.Body.to_string >|= fun body ->
    (*Printf.printf "Body of length: %d\n" (String.length body);*)
    body

  (** GET [url?body] and return the [Content-Type] header. *)
  let get_content_type_with_body_headers (url : string) body headers =
    let open Lwt.Infix in
    limited url @@ fun () ->
    let url_with_body = url ^ "?" ^ body in
    Cohttp_lwt_unix.Client.get ~headers (Uri.of_string url_with_body)
    >>= fun (resp, _) ->
    match Header.get (Response.headers resp) "content-type" with
    | Some ct -> Lwt.return ct
    | None -> Lwt.return "No content-type found"

  (** Status, all response headers (including repeated [Set-Cookie]), and
      body. Used by live OAuth ([DPoP-Nonce], CSRF cookies) where XRPC
      helpers drop headers. Does not follow redirects. *)
  let request_full (meth : Code.meth) (url : string) ?(body = "")
      (header_settings : (string * string) list) :
      (int * (string * string) list * string) Lwt.t =
    let open Lwt.Infix in
    limited url @@ fun () ->
    let headers = create_headers_from_pairs header_settings in
    let req_body = Cohttp_lwt.Body.of_string body in
    Cohttp_lwt_unix.Client.call ~headers ~body:req_body meth (Uri.of_string url)
    >>= fun (resp, resp_body) ->
    let status = resp |> Response.status |> Code.code_of_status in
    let hdrs = resp |> Response.headers |> Header.to_list in
    Cohttp_lwt.Body.to_string resp_body >|= fun body -> (status, hdrs, body)
end
