(** XRPC error objects returned by AT Protocol HTTP endpoints. *)
module Error = struct
  type t = { error : string; message : string }
  type error = t
  type error_type = [ `RateLimitExceeded of t | `Xrpc of t ]

  (** Parse XRPC [error] / [message] fields from [json]. Missing [error]
      is ["Unknown"]; missing [message] is empty. *)
  let parse_error_from_json json : t =
    let open Yojson.Safe.Util in
    let error =
      match json |> member "error" with `String s -> s | _ -> "Unknown"
    in
    let message =
      match json |> member "message" with `String s -> s | _ -> ""
    in
    { error; message }

  (** Parse an XRPC [error] / [message] JSON object. *)
  let of_json = parse_error_from_json

  (** Parse [error] from an HTTP body, or [None] if it is not an XRPC
      error object. *)
  let of_body (body : string) : t option =
    try
      let json = Yojson.Safe.from_string body in
      match Yojson.Safe.Util.member "error" json with
      | `String _ -> Some (parse_error_from_json json)
      | _ -> None
    with _ -> None

  (** [Some error] when [json] has an [error] string field. *)
  let check_for_error json : string option =
    let open Yojson.Safe.Util in
    match json |> member "error" with `String s -> Some s | _ -> None

  (** Classify [json] as [RateLimitExceeded] or a generic XRPC error. *)
  let parse_error json : error_type =
    let e = parse_error_from_json json in
    match e.error with
    | "RateLimitExceeded" -> `RateLimitExceeded e
    | _ -> `Xrpc e

  (** [error] or [error: message]. *)
  let to_string (e : t) : string =
    if e.message = "" then e.error else e.error ^ ": " ^ e.message

  (** True for [MethodNotImplemented] / [MethodNotFound]. *)
  let is_not_implemented (e : t) : bool =
    e.error = "MethodNotImplemented" || e.error = "MethodNotFound"

  (** Case-insensitive substring match (feature-disabled XRPC messages). *)
  let contains_ci hay needle =
    let h = String.lowercase_ascii hay and n = String.lowercase_ascii needle in
    let rec aux i =
      if i + String.length n > String.length h then false
      else if String.sub h i (String.length n) = n then true
      else aux (i + 1)
    in
    aux 0

  (* Local AppView implements some NSIDs but keeps them flag-off
     (e.g. InvalidRequest: Search v2 is not enabled). A local PDS can
     also reject a record $type it has not bundled yet. *)

  (** True when [InvalidRequest] means the NSID is flag-off ([not
      enabled] / [not available] / [unknown lexicon]). *)
  let is_feature_disabled (e : t) : bool =
    e.error = "InvalidRequest"
    && (contains_ci e.message "not enabled"
       || contains_ci e.message "not available"
       || contains_ci e.message "unknown lexicon")

  (** True when the host does not serve the NSID (not implemented or
      flag-off). *)
  let is_not_served (e : t) : bool =
    is_not_implemented e || is_feature_disabled e

  (** True when [json] is [MethodNotImplemented] or [MethodNotFound]. *)
  let is_not_implemented_json json : bool =
    match check_for_error json with
    | Some "MethodNotImplemented" | Some "MethodNotFound" -> true
    | _ -> false

  (** [is_not_served] for an XRPC JSON body. *)
  let is_not_served_json json : bool =
    match check_for_error json with
    | None -> false
    | Some _ -> is_not_served (of_json json)

  (** Raise [Failure] for a classified XRPC error. *)
  let handle_error error_type =
    match error_type with
    | `RateLimitExceeded e -> failwith ("RateLimitExceeded: " ^ e.message)
    | `Xrpc e -> failwith (to_string e)

  (** The XRPC error body for [e]: [{"error": ..., "message": ...}]
      ([message] omitted when empty). *)
  let to_json (e : t) : Yojson.Safe.t =
    `Assoc
      ((("error", `String e.error) :: [])
      @ if e.message = "" then [] else [ ("message", `String e.message) ])

  exception Xrpc_error of int * t
  (** Raised by the [Client] XRPC helpers, and so by every typed wrapper
      built on them ([Feed], [Actor], [Chat], [Ozone], ...), when the host
      answers with HTTP status 400 or above. The status comes first; the
      error comes from the XRPC error body, for example
      [Xrpc_error (401, { error = "ExpiredToken"; _ })].

      Without this, an error body would be parsed as an empty result. *)

  (** XRPC error name for an HTTP [status] whose body is not an XRPC
      error object (names follow the official [@atproto/xrpc] client). *)
  let name_of_status = function
    | 400 -> "InvalidRequest"
    | 401 -> "AuthenticationRequired"
    | 403 -> "Forbidden"
    | 404 -> "XRPCNotSupported"
    | 406 -> "NotAcceptable"
    | 413 -> "PayloadTooLarge"
    | 415 -> "UnsupportedMediaType"
    | 429 -> "RateLimitExceeded"
    | 500 -> "InternalServerError"
    | 501 -> "MethodNotImplemented"
    | 502 -> "UpstreamFailure"
    | 503 -> "NotEnoughResources"
    | 504 -> "UpstreamTimeout"
    | s when s >= 500 -> "InternalServerError"
    | _ -> "InvalidRequest"

  (** The error for an HTTP [status] and response [body]: the XRPC error
      object when the body is one, otherwise {!name_of_status} with the
      start of a non-HTML body as [message]. *)
  let of_response ~status (body : string) : t =
    match of_body body with
    | Some e -> e
    | None ->
        let body = String.trim body in
        let message =
          if body = "" || body.[0] = '<' then ""
          else if String.length body > 200 then String.sub body 0 200 ^ "..."
          else body
        in
        { error = name_of_status status; message }

  (** Raise {!Xrpc_error} when [status] is 400 or above. *)
  let check_response ~status (body : string) : unit =
    if status >= 400 then raise (Xrpc_error (status, of_response ~status body))

  let () =
    Printexc.register_printer (function
      | Xrpc_error (status, e) ->
          Some (Printf.sprintf "Xrpc_error(%d, %s)" status (to_string e))
      | _ -> None)
end
