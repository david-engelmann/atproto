open Cohttp_client
open Jose.Jwt

(** Session JWT helpers and [ATP_AUTH] / [ATP_HOST] / [ATP_PUBLIC]
    environment lookup. *)
module Auth = struct
  type auth = {
    exp : int;
    iat : int;
    scope : string;
    did : string;
    jti : string option;
    token : string;
    refresh_token : string option;
  }

  (* Live session record. [Session.session] is this type so Client / App
     can use host + Bearer without depending on Session. *)
  type session = {
    username : string;
    password : string;
    atp_host : string;
    auth : auth;
    did_doc : Yojson.Safe.t option;
  }

  (** PDS host from [ATP_HOST] (default [bsky.social]). *)
  let atp_host_from_env : string =
    try Sys.getenv "ATP_HOST" with Not_found -> "bsky.social"

  (** [Authorization: Bearer] header pair from the session access JWT. *)
  let bearer_token_from_session (s : session) : string * string =
    ("Authorization", "Bearer " ^ s.auth.token)

  let base_endpoint_from_env : string =
    let base_endpoint =
      try Sys.getenv "BASE_ENDPOINT" with Not_found -> "xrpc"
    in
    base_endpoint

  let get_base_endpoint : string =
    let base_endpoint = base_endpoint_from_env in
    let base_endpoint =
      if String.get base_endpoint (String.length base_endpoint - 1) = '/' then
        base_endpoint
      else base_endpoint ^ "/"
    in
    base_endpoint

  (* Local PDS stacks speak HTTP. Production hosts stay on HTTPS. *)
  let scheme_from_env : string =
    match Sys.getenv_opt "ATP_SCHEME" with
    | Some s ->
        let s = String.lowercase_ascii (String.trim s) in
        if s = "http" then "http" else "https"
    | None -> "https"

  (** [ATP_SCHEME://host] ([https] unless [ATP_SCHEME=http]). A [host]
      that already starts with [http://] or [https://] is an origin and is
      returned as given, less any trailing [/], so
      [~host:"http://localhost:2583"] works without [ATP_SCHEME]. *)
  let origin_of_host (host : string) : string =
    let has_prefix p =
      String.length host >= String.length p
      && String.lowercase_ascii (String.sub host 0 (String.length p)) = p
    in
    if has_prefix "http://" || has_prefix "https://" then
      let n = String.length host in
      if n > 0 && host.[n - 1] = '/' then String.sub host 0 (n - 1) else host
    else scheme_from_env ^ "://" ^ host

  let print_auth (a : auth) : unit =
    Printf.printf "exp: %d\n" a.exp;
    Printf.printf "iat: %d\n" a.iat;
    Printf.printf "scope: %s\n" a.scope;
    Printf.printf "did: %s\n" a.did;
    Printf.printf "jti: %s\n" (Option.value ~default:"None" a.jti);
    Printf.printf "token: %s\n" a.token;
    Printf.printf "refresh_token: %s\n"
      (Option.value ~default:"None" a.refresh_token)

  let split_atp_auth_string_on_colon (atp_auth : string) : string * string =
    match String.split_on_char ':' atp_auth with
    | [ username; password ] -> (username, password)
    | _ -> failwith "Invalid string format"

  let convert_atp_auth_string_to_tuple (atp_auth : string) : string * string =
    split_atp_auth_string_on_colon atp_auth

  let dummy_auth_markers =
    [
      "your.name@email.com";
      "pppp-ppp6";
      "julyjackson@gmail.com";
      "acrazyapppassword";
    ]

  let string_contains hay needle =
    let hlen = String.length hay in
    let nlen = String.length needle in
    let rec aux i =
      if i + nlen > hlen then false
      else if String.sub hay i nlen = needle then true
      else aux (i + 1)
    in
    aux 0

  (** True when [ATP_AUTH] is [user:password] and not a placeholder
      dummy pair. *)
  let has_live_credentials : bool =
    match Sys.getenv_opt "ATP_AUTH" with
    | None -> false
    | Some auth ->
        String.contains auth ':'
        && not (List.exists (string_contains auth) dummy_auth_markers)

  let env_truthy name =
    match Sys.getenv_opt name with
    | Some v ->
        let v = String.lowercase_ascii (String.trim v) in
        List.mem v [ "1"; "true"; "yes"; "on" ]
    | None -> false

  (** True when public-internet live hops may run ([ATP_PUBLIC] is
      truthy: [1] / [true] / [yes] / [on]). Default off so
      [opam install -t] / offline [with-test] never depend on
      plc.directory, AppView, or a public PDS. *)
  let public_live_enabled : bool = env_truthy "ATP_PUBLIC"

  (** [username, password] from [ATP_AUTH] ([user:password]). *)
  let username_and_password_from_env : string * string =
    let atp_auth =
      match Sys.getenv_opt "ATP_AUTH" with
      | Some auth -> auth
      | None -> "julyjackson@gmail.com:acrazyapppassword"
    in
    convert_atp_auth_string_to_tuple atp_auth

  let create_server_endpoint (query_name : string) : string =
    "com.atproto.server" ^ "." ^ query_name

  (** Parse [createSession] / [refreshSession] JSON into [auth]
      ([accessJwt] claims plus optional [refreshJwt]). *)
  let parse_auth json : auth =
    let open Yojson.Safe.Util in
    let token = json |> member "accessJwt" |> to_string in
    match unsafe_of_string token with
    | Ok jwt ->
        let claims = jwt.payload in
        let exp = claims |> member "exp" |> to_int in
        let iat = claims |> member "iat" |> to_int in
        let scope = claims |> member "scope" |> to_string in
        let did = claims |> member "sub" |> to_string in
        let jti =
          try
            let refresh_jwt = json |> member "refreshJwt" |> to_string in
            match unsafe_of_string refresh_jwt with
            | Ok jwt -> Some (jwt.payload |> member "jti" |> to_string)
            | Error _ -> None
          with _ -> None
        in
        let refresh_token =
          try Some (json |> member "refreshJwt" |> to_string) with _ -> None
        in
        { exp; iat; scope; did; jti; token; refresh_token }
    | Error _ -> failwith "Invalid JWT token"

  let convert_body_to_json (body : string) : Yojson.Safe.t =
    let json = Yojson.Safe.from_string body in
    json

  let create_session_url (personal_data_server : string) : string =
    let base_endpoint = get_base_endpoint in
    let create_session_endpoint = create_server_endpoint "createSession" in
    Printf.sprintf "%s/%s%s"
      (origin_of_host personal_data_server)
      base_endpoint create_session_endpoint

  let create_session_body ~identifier ~password ?auth_factor_token
      ?allow_takendown () : Yojson.Safe.t =
    let fields =
      [ ("identifier", `String identifier); ("password", `String password) ]
      @ (match auth_factor_token with
        | Some t -> [ ("authFactorToken", `String t) ]
        | None -> [])
      @
      match allow_takendown with
      | Some b -> [ ("allowTakendown", `Bool b) ]
      | None -> []
    in
    `Assoc fields

  (** POST [com.atproto.server.createSession] and return the raw body.
      Raises [Error.Error.Xrpc_error] on HTTP status 400 or above, for
      example [Xrpc_error (401, { error = "AuthenticationRequired"; _ })]
      for a wrong password. *)
  let make_auth_token_request ?auth_factor_token ?allow_takendown
      (username : string) (password : string) (personal_data_server : string) :
      string =
    let url = create_session_url personal_data_server in
    let data =
      Yojson.Safe.to_string
        (create_session_body ~identifier:username ~password ?auth_factor_token
           ?allow_takendown ())
    in
    let headers =
      Cohttp_client.create_headers_from_pairs
        [ Cohttp_client.application_json_setting_tuple ]
    in
    let status, body =
      Lwt_main.run (Cohttp_client.post_with_status url data headers)
    in
    Error.Error.check_response ~status body;
    body

  let refresh_session_url (personal_data_server : string) : string =
    let base_endpoint = get_base_endpoint in
    let refresh_endpoint = create_server_endpoint "refreshSession" in
    Printf.sprintf "%s/%s%s"
      (origin_of_host personal_data_server)
      base_endpoint refresh_endpoint

  (* com.atproto.server.refreshSession is POST with no input lexicon.
     Authorization is Bearer refreshJwt. Do not send a JSON body. *)

  (** POST [com.atproto.server.refreshSession] with Bearer [refreshJwt]
      (no JSON body). *)
  let refresh_auth_token_request (_access_jwt : string) (refresh_jwt : string)
      (_handle : string) (_did : string) (personal_data_server : string) :
      string =
    let url = refresh_session_url personal_data_server in
    let headers =
      Cohttp_client.create_headers_from_pairs
        [ ("Authorization", "Bearer " ^ refresh_jwt) ]
    in
    Lwt_main.run (Cohttp_client.post_request_with_headers url headers)

  (** True when [a.exp] is within one minute of now. *)
  let is_token_expired (a : auth) : bool =
    let expired_at = Ptime.of_float_s (float_of_int a.exp) |> Option.get in
    let expired_at =
      Ptime.add_span expired_at (Ptime.Span.of_int_s (-1 * 60)) |> Option.get
    in
    (* subtract 1 minute *)
    let datetime_now = Unix.gettimeofday () |> Ptime.of_float_s |> Option.get in
    Ptime.is_later ~than:expired_at datetime_now
end
