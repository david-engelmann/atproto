open Auth
open Cohttp_client
open App
open Http_client
open Response

(** Shared XRPC GET/POST helpers for AppView, chat, ozone, and admin clients. *)
module Client = struct
  let public_appview_host = "public.api.bsky.app"

  (* Local official @atproto/dev-env AppView is localhost:2584. *)
  let appview_host_from_env : string =
    match Sys.getenv_opt "ATP_APPVIEW_HOST" with
    | Some h ->
        let h = String.trim h in
        if h = "" then public_appview_host else h
    | None -> public_appview_host

  (* Production AppView DID. Local @atproto/dev-env writes ATP_APPVIEW_DID. *)
  let appview_did_from_env : string =
    match Sys.getenv_opt "ATP_APPVIEW_DID" with
    | Some d ->
        let d = String.trim d in
        if d = "" then "did:web:api.bsky.app" else d
    | None -> "did:web:api.bsky.app"

  (* Local official @atproto/dev-env Ozone is localhost:2587. *)
  let ozone_host_from_env : string =
    match Sys.getenv_opt "ATP_OZONE_HOST" with
    | Some h ->
        let h = String.trim h in
        if h = "" then "localhost:2587" else h
    | None -> "localhost:2587"

  (* Local @atproto/dev-env writes ATP_OZONE_DID. Empty when unset. *)
  let ozone_did_from_env : string =
    match Sys.getenv_opt "ATP_OZONE_DID" with
    | Some d -> String.trim d
    | None -> ""

  let bearer_jwt (token : string) : string * string =
    ("Authorization", "Bearer " ^ token)

  let string_member json field =
    match Yojson.Safe.Util.member field json with `String s -> s | _ -> ""

  let string_opt json field =
    match Yojson.Safe.Util.member field json with
    | `String s -> Some s
    | _ -> None

  let int_opt json field =
    match Yojson.Safe.Util.member field json with
    | `Int n -> Some n
    | `Intlit s -> ( try Some (int_of_string s) with _ -> None)
    | _ -> None

  let int_member json field = Option.value ~default:0 (int_opt json field)

  let bool_opt json field =
    match Yojson.Safe.Util.member field json with
    | `Bool b -> Some b
    | _ -> None

  let bool_member json field = Option.value ~default:false (bool_opt json field)

  let list_member json field =
    match Yojson.Safe.Util.member field json with `List xs -> xs | _ -> []

  let opt_pair k v = match v with Some s -> [ (k, s) ] | None -> []

  let opt_int k v =
    match v with Some n -> [ (k, string_of_int n) ] | None -> []

  let opt_bool k v =
    match v with Some b -> [ (k, string_of_bool b) ] | None -> []

  let repeat_param key values = List.map (fun v -> (key, v)) values

  let request_headers ?session ?bearer ?(extra = []) () =
    let pairs =
      Cohttp_client.application_json_setting_tuple
      ::
      (match bearer with
      | Some token -> [ bearer_jwt token ]
      | None -> (
          match session with
          | Some s -> [ Auth.bearer_token_from_session s ]
          | None -> []))
      @ extra
    in
    Cohttp_client.create_headers_from_pairs pairs

  (* Without a session, repo / server / temp / identity methods go to the
     entryway ([ATP_HOST], default bsky.social): the public AppView answers
     describeRepo, listRecords, describeServer, and the temp methods with
     501. Everything else defaults to the public AppView. *)
  let sessionless_entryway_prefixes =
    [
      "com.atproto.repo.";
      "com.atproto.server.";
      "com.atproto.temp.";
      "com.atproto.identity.";
    ]

  let starts_with prefix s =
    String.length s >= String.length prefix
    && String.sub s 0 (String.length prefix) = prefix

  (** Host for a call: [host], else the session's PDS, else the entryway
      ([ATP_HOST]) for [com.atproto.repo] / [server] / [temp] /
      [identity] NSIDs, else the public AppView. *)
  let host_of ?session ?host ?(nsid = "") () =
    match host with
    | Some h -> h
    | None -> (
        match session with
        | Some s -> s.Auth.atp_host
        | None ->
            if
              List.exists
                (fun p -> starts_with p nsid)
                sessionless_entryway_prefixes
            then Auth.atp_host_from_env
            else public_appview_host)

  let nsid_url ?session ?host nsid =
    App.create_endpoint_url
      (App.create_public_base_url ~host:(host_of ?session ?host ~nsid ()) ())
      nsid

  (* XRPC procedures with no output lexicon return an empty body. *)
  let json_of_body (body : string) : Yojson.Safe.t =
    let body = String.trim body in
    if body = "" then `Assoc [] else Yojson.Safe.from_string body

  (* Every helper below raises Error.Xrpc_error on HTTP status >= 400, so
     an error body is never parsed as an empty result. *)
  let body_if_ok ((status, body) : int * string) : string =
    Error.Error.check_response ~status body;
    body

  (** XRPC GET [nsid] returning the raw body string. Auth from [session]
      or [bearer]; optional [host] and extra headers. Raises
      [Error.Error.Xrpc_error] on HTTP status 400 or above. *)
  let get_text ?session ?host ?bearer ?(extra = []) nsid pairs =
    let headers = request_headers ?session ?bearer ~extra () in
    let url = nsid_url ?session ?host nsid in
    let body = Cohttp_client.create_body_from_pairs pairs in
    let status, _, body =
      Lwt_main.run (Cohttp_client.get_following (url ^ "?" ^ body) headers)
    in
    body_if_ok (status, body)

  (** XRPC GET [nsid] with query [pairs]. Auth from [session] or
      [bearer]; optional [host] and extra headers. Raises
      [Error.Error.Xrpc_error] on HTTP status 400 or above. *)
  let get_json ?session ?host ?bearer ?extra nsid pairs =
    get_text ?session ?host ?bearer ?extra nsid pairs |> json_of_body

  (** XRPC POST [nsid] with JSON [data]. Auth from [session] or
      [bearer]; optional [host] and extra headers. Raises
      [Error.Error.Xrpc_error] on HTTP status 400 or above. *)
  let post_json ?session ?host ?bearer ?(extra = []) nsid data =
    let headers = request_headers ?session ?bearer ~extra () in
    let url = nsid_url ?session ?host nsid in
    Lwt_main.run (Cohttp_client.post_with_status url data headers)
    |> body_if_ok |> json_of_body

  let header_pairs ?session ?bearer ?(extra = []) () =
    Cohttp_client.application_json_setting_tuple
    ::
    (match bearer with
    | Some token -> [ bearer_jwt token ]
    | None -> (
        match session with
        | Some s -> [ Auth.bearer_token_from_session s ]
        | None -> []))
    @ extra

  (** XRPC GET [nsid] with query [pairs] via [Http_client] HTTP/2 TLS.
      For public HTTPS XRPC that needs status/response headers. Auth
      from [session] or [bearer]; optional [host] and extra headers.
      Hosts with an explicit port (local stacks) stay on Cohttp. *)
  let get_json_h2 ?session ?host ?bearer ?(extra = []) nsid pairs =
    let host = host_of ?session ?host ~nsid () in
    if String.contains host ':' then
      get_json ?session ~host ?bearer ~extra nsid pairs
    else
      let headers = header_pairs ?session ?bearer ~extra () in
      let url = Http_client.xrpc_url ~host nsid ~query:pairs () in
      let resp = Http_client.run (Http_client.get url ~headers ()) in
      (resp.Response.status_code, Response.body_string resp)
      |> body_if_ok |> json_of_body

  (** XRPC POST [nsid] with JSON [data] via [Http_client] HTTP/2 TLS.
      For public HTTPS XRPC that needs status/response headers. Auth
      from [session] or [bearer]; optional [host] and extra headers.
      Hosts with an explicit port (local stacks) stay on Cohttp. *)
  let post_json_h2 ?session ?host ?bearer ?(extra = []) nsid data =
    let host = host_of ?session ?host ~nsid () in
    if String.contains host ':' then
      post_json ?session ~host ?bearer ~extra nsid data
    else
      let headers = header_pairs ?session ?bearer ~extra () in
      let resp =
        Http_client.run
          (Http_client.xrpc_post ~host ~nsid ~headers ~body:data ())
      in
      (resp.Response.status_code, Response.body_string resp)
      |> body_if_ok |> json_of_body

  (* PDS accessJwt is at+jwt. AppView requires a service-auth JWT
     (com.atproto.server.getServiceAuth, aud=AppView DID, lxm=NSID).
     OAuth sessions mint the same JWT with Oauth.get_service_auth (DPoP)
     and pass it here as ~bearer — Client cannot depend on Oauth. *)

  (** Mint [com.atproto.server.getServiceAuth] for [aud] / [lxm] using
      the session [at+jwt]. AppView, Ozone, and hosted chat want this
      JWT, not the PDS access token. Chat [aud] is [Chat.service_aud]. *)
  let get_service_auth (s : Auth.session) ~aud ~lxm () : string =
    let json =
      get_json ~session:s "com.atproto.server.getServiceAuth"
        [ ("aud", aud); ("lxm", lxm) ]
    in
    match Yojson.Safe.Util.member "token" json with
    | `String t when String.trim t <> "" -> t
    | _ -> failwith ("getServiceAuth failed: " ^ Yojson.Safe.to_string json)

  (** XRPC GET against AppView ([ATP_APPVIEW_HOST]). With a session,
      mints a service-auth JWT ([aud] = AppView DID, [lxm] = [nsid]). *)
  let get_json_appview ?session ?host ?aud ?(extra = []) nsid pairs =
    let host = match host with Some h -> h | None -> appview_host_from_env in
    match session with
    | None -> get_json ~host ~extra nsid pairs
    | Some s ->
        let aud = match aud with Some a -> a | None -> appview_did_from_env in
        let token = get_service_auth s ~aud ~lxm:nsid () in
        get_json ~host ~bearer:token ~extra nsid pairs

  (** XRPC POST against AppView. With a session, mints a service-auth
      JWT like [get_json_appview]. *)
  let post_json_appview ?session ?host ?aud ?(extra = []) nsid data =
    let host = match host with Some h -> h | None -> appview_host_from_env in
    match session with
    | None -> post_json ~host ~extra nsid data
    | Some s ->
        let aud = match aud with Some a -> a | None -> appview_did_from_env in
        let token = get_service_auth s ~aud ~lxm:nsid () in
        post_json ~host ~bearer:token ~extra nsid data
end
