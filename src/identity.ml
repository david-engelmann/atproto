open Session

(** Handle / DID resolution ([com.atproto.identity]). No auth required. *)
module Identity = struct
  type resolved_handle = { did : string }

  type resolved_identity = {
    did : string;
    handle : string option;
    pds : string option;
  }

  let create_identity_endpoint (query_name : string) : string =
    "com.atproto.identity." ^ query_name

  let parse_resolved_handle json : resolved_handle =
    let open Yojson.Safe.Util in
    match json |> member "did" with
    | `String did -> { did }
    | _ -> failwith "Identity.resolve_handle: missing did"

  let host_from ?host ?session () =
    match host with
    | Some h -> h
    | None -> (
        match session with
        | Some s -> s.Session.atp_host
        | None -> Session.atp_host_from_env)

  (** True when [host] names this machine: [localhost], [127.0.0.1] or
      [::1], given bare, with a port, or as an origin such as
      [http://localhost:2583]. *)
  let host_is_local host =
    let h = String.lowercase_ascii (String.trim host) in
    let drop prefix s =
      let n = String.length prefix in
      if String.length s >= n && String.sub s 0 n = prefix then
        String.sub s n (String.length s - n)
      else s
    in
    let h = drop "https://" (drop "http://" h) in
    let h =
      match String.index_opt h '/' with Some i -> String.sub h 0 i | None -> h
    in
    let bare =
      if String.length h > 0 && h.[0] = '[' then
        match String.index_opt h ']' with
        | Some i -> String.sub h 0 (i + 1)
        | None -> h
      else
        match String.split_on_char ':' h with
        | [ b ] | [ b; _ ] -> b
        | _ -> h (* bare IPv6 such as ::1 *)
    in
    List.mem bare [ "localhost"; "127.0.0.1"; "[::1]"; "::1" ]

  (** PLC directory origin: [PLC_ORIGIN], or [http://localhost:2582] on a
      local PDS. *)
  let plc_directory ?host ?session () : string option =
    match Sys.getenv_opt "PLC_ORIGIN" with
    | Some o when String.trim o <> "" -> Some (String.trim o)
    | _ ->
        if host_is_local (host_from ?host ?session ()) then
          Some "http://localhost:2582"
        else None

  (* Always pass [host] so unauthenticated calls use [ATP_HOST], not
     Client's public AppView default. *)
  let get_json ?host ?session nsid pairs =
    Client.Client.get_json ?session
      ~host:(host_from ?host ?session ())
      nsid pairs

  let raise_xrpc json =
    failwith ("Identity: " ^ Error.Error.to_string (Error.Error.of_json json))

  let raise_if_xrpc json =
    match Error.Error.check_for_error json with
    | Some _ -> raise_xrpc json
    | None -> json

  (** Query pairs for [com.atproto.identity.resolveHandle]. *)
  let resolve_handle_body ~handle : (string * string) list =
    [ ("handle", handle) ]

  (** Query pairs for [com.atproto.identity.resolveDid]. *)
  let resolve_did_body ~did : (string * string) list = [ ("did", did) ]

  (** Query pairs for [com.atproto.identity.resolveIdentity]. *)
  let resolve_identity_query ~identifier : (string * string) list =
    [ ("identifier", identifier) ]

  (** Host of a service endpoint URL (scheme and path stripped). *)
  let host_of_service_endpoint (url : string) : string =
    let strip prefix =
      let plen = String.length prefix in
      if String.length url >= plen && String.sub url 0 plen = prefix then
        String.sub url plen (String.length url - plen)
      else url
    in
    let rest =
      let after_https = strip "https://" in
      if after_https = url then strip "http://" else after_https
    in
    match String.index_opt rest '/' with
    | None -> rest
    | Some i -> String.sub rest 0 i

  (** Resolve [handle] to a DID via [com.atproto.identity.resolveHandle].
      Optional [host] / [session] select the PDS; otherwise [ATP_HOST] or
      [bsky.social]. *)
  let resolve_handle ?host ?session (handle : string) : resolved_handle =
    get_json ?host ?session
      (create_identity_endpoint "resolveHandle")
      (resolve_handle_body ~handle)
    |> raise_if_xrpc |> parse_resolved_handle

  type did_resolution = {
    did_doc : Yojson.Safe.t;
    document : Did_plc.Did_plc.did_document option;
  }

  (** Parse [resolveDid] JSON into [didDoc] and optional
      [Did_plc.did_document]. *)
  let parse_did_resolution json : did_resolution =
    let open Yojson.Safe.Util in
    let did_doc =
      match json |> member "didDoc" with `Null -> json | other -> other
    in
    let document =
      try Some (Did_plc.Did_plc.parse_document did_doc) with _ -> None
    in
    { did_doc; document }

  let document_json_of_did ?host ?session (did : string) : Yojson.Safe.t =
    let directory = plc_directory ?host ?session () in
    if Did_plc.Did_plc.is_plc_did did then
      Did_plc.Did_plc.resolve_json ?directory did
    else if Did_web.Did_web.is_web_did did then Did_web.Did_web.resolve_json did
    else
      failwith
        "Identity.resolve_did: directory fallback supports did:plc and did:web"

  (* Official resolveDid output is { didDoc }. PDS 0.5.x and production
     entryway currently 501 MethodNotImplemented; fall back to PLC / did:web. *)
  let resolve_did_via_directory ?host ?session (did : string) : Yojson.Safe.t =
    `Assoc [ ("didDoc", document_json_of_did ?host ?session did) ]

  (** Fetch a DID document via [com.atproto.identity.resolveDid].
      Falls back to the PLC directory or did:web when the PDS returns
      [MethodNotImplemented] (common on PDS 0.5.x). *)
  let resolve_did ?host ?session (did : string) : Yojson.Safe.t =
    match
      get_json ?host ?session
        (create_identity_endpoint "resolveDid")
        (resolve_did_body ~did)
    with
    | json -> raise_if_xrpc json
    | exception Error.Error.Xrpc_error (_, e)
      when Error.Error.is_not_implemented e ->
        resolve_did_via_directory ?host ?session did

  (** Parsed {!resolve_did}: raw [didDoc] plus optional
      [Did_plc.did_document]. *)
  let resolve_did_parsed ?host ?session (did : string) : did_resolution =
    resolve_did ?host ?session did |> parse_did_resolution

  (** Resolve a handle or DID to [did], optional [handle], and [pds].
      Supports did:plc, did:web, and did:key. *)
  let resolve ?host ?session (actor : string) : resolved_identity =
    let directory = plc_directory ?host ?session () in
    if String.length actor >= 4 && String.sub actor 0 4 = "did:" then
      let doc =
        if Did_plc.Did_plc.is_plc_did actor then
          Did_plc.Did_plc.resolve ?directory actor
        else if Did_web.Did_web.is_web_did actor then
          Did_web.Did_web.resolve actor
        else if Did_key.Did_key.is_did_key actor then
          {
            id = actor;
            also_known_as = [];
            verification_method = [];
            service = [];
          }
        else
          failwith
            "Identity.resolve: only did:plc, did:web, and did:key are \
             supported for DID input"
      in
      {
        did = doc.Did_plc.Did_plc.id;
        handle = Did_plc.Did_plc.handle_of_document doc;
        pds = Did_plc.Did_plc.pds_endpoint doc;
      }
    else
      let resolved = resolve_handle ?host ?session actor in
      let did = resolved.did in
      if Did_plc.Did_plc.is_plc_did did then
        let doc = Did_plc.Did_plc.resolve ?directory did in
        {
          did;
          handle = Did_plc.Did_plc.handle_of_document doc;
          pds = Did_plc.Did_plc.pds_endpoint doc;
        }
      else if Did_web.Did_web.is_web_did did then
        let doc = Did_web.Did_web.resolve did in
        {
          did;
          handle = Did_plc.Did_plc.handle_of_document doc;
          pds = Did_plc.Did_plc.pds_endpoint doc;
        }
      else { did; handle = Some actor; pds = None }

  type identity_info = {
    did : string;
    handle : string;
    did_doc : Yojson.Safe.t option;
  }

  (** Parse [com.atproto.identity.defs#identityInfo] JSON. *)
  let parse_identity_info json : identity_info =
    let open Yojson.Safe.Util in
    {
      did = json |> member "did" |> to_string;
      handle = (match json |> member "handle" with `String s -> s | _ -> "");
      did_doc =
        (match json |> member "didDoc" with
        | `Null -> None
        | `Assoc _ as doc -> Some doc
        | _ -> None);
    }

  let resolve_identity_via_directory ?host ?session (identifier : string) :
      identity_info =
    let did, handle =
      if String.length identifier >= 4 && String.sub identifier 0 4 = "did:"
      then
        let doc_json = document_json_of_did ?host ?session identifier in
        let doc = Did_plc.Did_plc.parse_document doc_json in
        ( doc.Did_plc.Did_plc.id,
          Option.value ~default:"handle.invalid"
            (Did_plc.Did_plc.handle_of_document doc) )
      else
        let resolved = resolve_handle ?host ?session identifier in
        (resolved.did, identifier)
    in
    {
      did;
      handle;
      did_doc =
        (try Some (document_json_of_did ?host ?session did) with _ -> None);
    }

  (** Resolve a handle or DID to [did], [handle], and optional [didDoc].
      Same XRPC-then-directory fallback as {!resolve_did}. *)
  let resolve_identity ?host ?session (identifier : string) : identity_info =
    match
      get_json ?host ?session
        (create_identity_endpoint "resolveIdentity")
        (resolve_identity_query ~identifier)
    with
    | json -> raise_if_xrpc json |> parse_identity_info
    | exception Error.Error.Xrpc_error (_, e)
      when Error.Error.is_not_implemented e ->
        resolve_identity_via_directory ?host ?session identifier

  (** JSON body for [com.atproto.identity.updateHandle]. *)
  let update_handle_body (handle : string) : Yojson.Safe.t =
    `Assoc [ ("handle", `String handle) ]

  type recommended_did_credentials = {
    rotation_keys : string list;
    also_known_as : string list;
    verification_methods : Yojson.Safe.t;
    services : Yojson.Safe.t;
  }

  (** Parse [com.atproto.identity.getRecommendedDidCredentials] output. *)
  let parse_recommended_did_credentials json : recommended_did_credentials =
    let open Yojson.Safe.Util in
    let strings field =
      match json |> member field with
      | `List items ->
          List.filter_map (function `String s -> Some s | _ -> None) items
      | _ -> []
    in
    {
      rotation_keys = strings "rotationKeys";
      also_known_as = strings "alsoKnownAs";
      verification_methods = json |> member "verificationMethods";
      services = json |> member "services";
    }

  (** JSON body for [com.atproto.identity.signPlcOperation]. *)
  let sign_plc_operation_body ?token ?rotation_keys ?also_known_as
      ?verification_methods ?services () : Yojson.Safe.t =
    let str_list xs = `List (List.map (fun s -> `String s) xs) in
    let fields =
      (match token with Some t -> [ ("token", `String t) ] | None -> [])
      @ (match rotation_keys with
        | Some ks -> [ ("rotationKeys", str_list ks) ]
        | None -> [])
      @ (match also_known_as with
        | Some aka -> [ ("alsoKnownAs", str_list aka) ]
        | None -> [])
      @ (match verification_methods with
        | Some v -> [ ("verificationMethods", v) ]
        | None -> [])
      @ match services with Some s -> [ ("services", s) ] | None -> []
    in
    `Assoc fields

  (** JSON body for [com.atproto.identity.submitPlcOperation]
      ([operation] wrapper). *)
  let submit_plc_operation_body (operation : Yojson.Safe.t) : Yojson.Safe.t =
    `Assoc [ ("operation", operation) ]

  (** DNS TXT name for handle verification ([_atproto.handle]). *)
  let handle_txt_name = Syntax.Syntax.handle_txt_name

  (** DID from an [_atproto] TXT value ([did=did:...]). *)
  let parse_txt_did = Syntax.Syntax.parse_txt_did

  (** HTTPS URL for handle verification ([/.well-known/atproto-did]). *)
  let handle_well_known_url = Syntax.Syntax.handle_well_known_url

  (** DID from a [/.well-known/atproto-did] body. *)
  let parse_well_known_did = Syntax.Syntax.parse_well_known_did

  (** Update the account handle via [com.atproto.identity.updateHandle]. *)
  let update_handle (s : Session.session) ~handle () : unit =
    ignore
      (Client.Client.post_json ~session:s "com.atproto.identity.updateHandle"
         (Yojson.Safe.to_string (update_handle_body handle)))

  (** Recommended rotation keys and DID fields via
      [com.atproto.identity.getRecommendedDidCredentials]. *)
  let get_recommended_did_credentials (s : Session.session) :
      recommended_did_credentials =
    Client.Client.get_json ~session:s
      "com.atproto.identity.getRecommendedDidCredentials" []
    |> parse_recommended_did_credentials

  (** Sign a PLC operation via [com.atproto.identity.signPlcOperation].
      Optional [token] comes from {!request_plc_operation_signature}. *)
  let sign_plc_operation (s : Session.session) ?token ?rotation_keys
      ?also_known_as ?verification_methods ?services () : Yojson.Safe.t =
    Client.Client.post_json ~session:s "com.atproto.identity.signPlcOperation"
      (Yojson.Safe.to_string
         (sign_plc_operation_body ?token ?rotation_keys ?also_known_as
            ?verification_methods ?services ()))

  (** Submit a signed PLC operation via
      [com.atproto.identity.submitPlcOperation]. *)
  let submit_plc_operation (s : Session.session) ~operation () : unit =
    ignore
      (Client.Client.post_json ~session:s
         "com.atproto.identity.submitPlcOperation"
         (Yojson.Safe.to_string (submit_plc_operation_body operation)))

  (** Email a PLC-operation signature token via
      [com.atproto.identity.requestPlcOperationSignature]. *)
  let request_plc_operation_signature (s : Session.session) : unit =
    ignore
      (Client.Client.post_json ~session:s
         "com.atproto.identity.requestPlcOperationSignature" "")

  (** JSON body for [com.atproto.identity.refreshIdentity]. *)
  let refresh_identity_body ~identifier : Yojson.Safe.t =
    `Assoc [ ("identifier", `String identifier) ]

  (** Re-resolve [identifier] via [com.atproto.identity.refreshIdentity]. *)
  let refresh_identity ?session ?host ~identifier () : identity_info =
    Client.Client.post_json ?session ?host
      "com.atproto.identity.refreshIdentity"
      (Yojson.Safe.to_string (refresh_identity_body ~identifier))
    |> parse_identity_info
end
