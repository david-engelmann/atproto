open Session
open Client
open Embed

(** app.bsky.video — hosted Bluesky video client ([video.bsky.app]).

    This is a client for the hosted video service. It does not run a
    transcoder. Official TestNetwork does not start one. The
    production path is:

    1. mint a PDS-scoped service-auth token ([pds_audience] from the
       session DID document [#atproto_pds] host, else [s.atp_host];
       [lxm] = [upload_blob_lxm]; ~30 min [recommended_exp])
    2. optionally [get_upload_limits], which mints its own token: the
       video service wants its own DID as audience for this call
       ([service_did] + [upload_limits_lxm])
    3. POST bytes to [upload_video], or multipart
       [start_upload] / [upload_part] / [finish_upload]
    4. poll [get_job_status] / [ensure_blob] until a blob ref is present
       ([already_exists] is not a hard failure when a blob is present)
    5. embed the blob with [video_embed_json] / [embed_of_job] on
       [Records.post] — the create embed is the blob ref, not the
       later [app.bsky.embed.video#view] playlist *)
module Video = struct
  (** Hosted video service hostname (["video.bsky.app"]). *)
  let default_host = "video.bsky.app"

  (** NSID for raw-byte upload ([app.bsky.video.uploadVideo]). *)
  let upload_nsid = "app.bsky.video.uploadVideo"

  (** Service-auth [lxm] for video upload tokens
      ([com.atproto.repo.uploadBlob]). *)
  let upload_blob_lxm = "com.atproto.repo.uploadBlob"

  (** Recommended service-auth lifetime for video upload (1800s). *)
  let recommended_exp_seconds = 1800L

  type job_status = {
    job_id : string;
    did : string;
    state : string;
    progress : int option;
    error : string option;
    failure_code : string option;
    message : string option;
    blob : Yojson.Safe.t option;
  }

  type upload_limits = {
    can_upload : bool;
    remaining_daily_videos : int option;
    remaining_daily_bytes : int option;
    message : string option;
    error : string option;
  }

  type job_phase = Completed | Failed | In_progress
  type aspect_ratio = { width : int; height : int }

  let host_of_endpoint (url : string) : string =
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

  let pds_host_of_did_doc (json : Yojson.Safe.t) : string option =
    try
      match
        Did_plc.Did_plc.pds_endpoint (Did_plc.Did_plc.parse_document json)
      with
      | Some ep -> Some (host_of_endpoint ep)
      | None -> None
    with _ -> None

  (** PDS service-auth audience ([did:web:<pds-host>]). Optional [host]
      wins; else the session DID document [#atproto_pds] endpoint
      (entryway [s.atp_host] is often [bsky.social], not the PDS). *)
  let pds_audience ?host (s : Session.session) : string =
    let raw =
      match host with
      | Some h -> h
      | None -> (
          match Option.bind s.Session.did_doc pds_host_of_did_doc with
          | Some h -> h
          | None -> s.Session.atp_host)
    in
    "did:web:" ^ host_of_endpoint raw

  (** Unix expiry for a video upload token ([now] plus
      [recommended_exp_seconds]). *)
  let recommended_exp ?(now = Unix.gettimeofday ()) () : int64 =
    Int64.add (Int64.of_float now) recommended_exp_seconds

  (** Video host from [ATP_VIDEO_HOST], else [default_host]. *)
  let host_from_env : string =
    match Sys.getenv_opt "ATP_VIDEO_HOST" with
    | Some h ->
        let h = String.trim h in
        if h = "" then default_host else h
    | None -> default_host

  (** Hosted video hostname ([host], or [ATP_VIDEO_HOST] /
      [default_host]). *)
  let video_host ?host () =
    match host with Some h -> h | None -> host_from_env

  (** Query pairs for [com.atproto.server.getServiceAuth] on the video
      upload path ([pds_audience] + [upload_blob_lxm] +
      [recommended_exp]). *)
  let upload_service_auth_body ?pds_host ?exp (s : Session.session) :
      (string * string) list =
    let exp = match exp with Some e -> e | None -> recommended_exp () in
    Server.Server.get_service_auth_body
      ~aud:(pds_audience ?host:pds_host s)
      ~lxm:upload_blob_lxm ~exp ()

  (** Mint a PDS-scoped service-auth JWT ([pds_audience] +
      [upload_blob_lxm], [recommended_exp]). Password [at+jwt]
      sessions. OAuth DPoP uses [Oauth.get_service_auth] with the same
      aud / lxm / exp. *)
  let mint_upload_token (s : Session.session) ?pds_host ?exp () : string =
    let aud = pds_audience ?host:pds_host s in
    let exp = match exp with Some e -> e | None -> recommended_exp () in
    (Server.Server.get_service_auth s ~aud ~lxm:upload_blob_lxm ~exp ()).token

  (** [lxm] for {!get_upload_limits}. *)
  let upload_limits_lxm = "app.bsky.video.getUploadLimits"

  (** DID of the video service ([did:web:video.bsky.app] by default). *)
  let service_did ?host () : string =
    "did:web:" ^ host_of_endpoint (video_host ?host ())

  (** Mint the service-auth JWT for {!get_upload_limits_service}
      ([service_did] + [upload_limits_lxm]). The upload token does not
      work there: its audience is the PDS. *)
  let mint_upload_limits_token ?host (s : Session.session) : string =
    (Server.Server.get_service_auth s ~aud:(service_did ?host ())
       ~lxm:upload_limits_lxm ())
      .token

  (** Query pairs for [app.bsky.video.getJobStatus]. [get_job_status]
      shares this. *)
  let get_job_status_body ~job_id () : (string * string) list =
    [ ("jobId", job_id) ]

  (** Query pairs for [app.bsky.video.getUploadStatus].
      [get_upload_status] shares this. *)
  let get_upload_status_body ~job_id () : (string * string) list =
    [ ("jobId", job_id) ]

  (** Query pairs for [app.bsky.video.uploadVideo] ([did] / [name]).
      [upload_video_url] shares this. *)
  let upload_video_body ~did ~name () : (string * string) list =
    [ ("did", did); ("name", name) ]

  let parse_job_status json : job_status =
    {
      job_id = Client.string_member json "jobId";
      did = Client.string_member json "did";
      state = Client.string_member json "state";
      progress = Client.int_opt json "progress";
      error = Client.string_opt json "error";
      failure_code = Client.string_opt json "failureCode";
      message = Client.string_opt json "message";
      blob =
        (match Yojson.Safe.Util.member "blob" json with
        | `Null -> None
        | other -> Some other);
    }

  let parse_job_status_response json : job_status =
    match Yojson.Safe.Util.member "jobStatus" json with
    | `Assoc _ as inner -> parse_job_status inner
    | _ -> parse_job_status json

  let parse_upload_limits json : upload_limits =
    {
      can_upload = Client.bool_member json "canUpload";
      remaining_daily_videos = Client.int_opt json "remainingDailyVideos";
      remaining_daily_bytes = Client.int_opt json "remainingDailyBytes";
      message = Client.string_opt json "message";
      error = Client.string_opt json "error";
    }

  (** Map a job [state] string to [Completed] / [Failed] / [In_progress]. *)
  let classify_state (state : string) : job_phase =
    let upper =
      String.map
        (function 'a' .. 'z' as c -> Char.chr (Char.code c - 32) | c -> c)
        state
    in
    if upper = "JOB_STATE_COMPLETED" || upper = "COMPLETED" then Completed
    else if upper = "JOB_STATE_FAILED" || upper = "FAILED" then Failed
    else In_progress

  (** True when [st] already carries a blob ref. *)
  let blob_ready (st : job_status) : bool = Option.is_some st.blob

  (* already_exists is not a hard failure — the tutorial notes the job
     may still carry a blob ref that can be embedded. *)

  (** True when [st] is [Completed] or already carries a blob ref. *)
  let is_completed (st : job_status) : bool =
    classify_state st.state = Completed || blob_ready st

  (** True when [st] is [Failed] and has no blob ref. *)
  let is_failed (st : job_status) : bool =
    classify_state st.state = Failed && not (blob_ready st)

  (** True when [st] is completed, failed, or already carries a blob
      ref. *)
  let is_terminal (st : job_status) : bool =
    blob_ready st
    ||
    match classify_state st.state with
    | Completed | Failed -> true
    | In_progress -> false

  (** True when [st.error] is [already_exists] (not a hard failure;
      the job may still carry a blob ref). *)
  let already_exists (st : job_status) : bool =
    match st.error with
    | Some e ->
        let upper =
          String.map
            (function 'a' .. 'z' as c -> Char.chr (Char.code c - 32) | c -> c)
            e
        in
        upper = "ALREADY_EXISTS"
    | None -> false

  let parse_upload_response json : job_status =
    let st = parse_job_status_response json in
    (* already_exists may put jobId / blob on the error object itself. *)
    if st.job_id = "" then
      match Yojson.Safe.Util.member "jobId" json with
      | `String id -> { st with job_id = id }
      | _ -> st
    else st

  (** Job status via [app.bsky.video.getJobStatus]. Hosted video
      service (default [video.bsky.app]); client poll only. Shares
      [get_job_status_body]. *)
  let get_job_status ?session ?host ~job_id () : job_status =
    Client.get_json ?session ~host:(video_host ?host ())
      "app.bsky.video.getJobStatus"
      (get_job_status_body ~job_id ())
    |> parse_job_status_response

  (** Daily upload limits via [app.bsky.video.getUploadLimits] on the
      video host with a service-auth [token] from
      [mint_upload_limits_token]. *)
  let get_upload_limits_service ?host ~token () : upload_limits =
    Client.get_json ~host:(video_host ?host ()) ~bearer:token
      "app.bsky.video.getUploadLimits" []
    |> parse_upload_limits

  (** Daily upload limits on the hosted video service. Mints
      [mint_upload_limits_token] unless [token] is given. *)
  let get_upload_limits ?host ?token (s : Session.session) : upload_limits =
    let token =
      match token with
      | Some t -> t
      | None -> mint_upload_limits_token ?host s
    in
    get_upload_limits_service ?host ~token ()

  (** XRPC URL for [app.bsky.video.uploadVideo] on the hosted video
      service (default [video.bsky.app]). Query params are [did] and
      [name]. Shares [upload_video_body]. Client URL helper only —
      this is not a local transcoder. *)
  let upload_video_url ?host ~did ~name () =
    let base = Client.nsid_url ~host:(video_host ?host ()) upload_nsid in
    let qs =
      Cohttp_client.Cohttp_client.create_body_from_pairs
        (upload_video_body ~did ~name ())
    in
    if qs = "" then base else base ^ "?" ^ qs

  let upload_header_pairs ~token ~content_type =
    [ ("Authorization", "Bearer " ^ token); ("Content-Type", content_type) ]

  (* An error status whose body still names a job (the service answers
     [already_exists] this way for a video it has seen) is a job status,
     as the Bluesky app reads it. Any other error status raises. *)
  let upload_response ~status (body : string) : job_status =
    if status < 400 then parse_upload_response (Yojson.Safe.from_string body)
    else
      let job =
        match Yojson.Safe.from_string body with
        | json -> (
            match Yojson.Safe.Util.member "jobId" json with
            | `String id when id <> "" -> Some (parse_upload_response json)
            | _ -> None)
        | exception Yojson.Json_error _ -> None
      in
      match job with
      | Some st -> st
      | None ->
          Error.Error.check_response ~status body;
          assert false

  (** POST bytes to [app.bsky.video.uploadVideo] with a service-auth
      [token]. Client upload only — this is not a local transcoder.

      An error response that carries a [jobId] (the service's
      [already_exists] for a video it has already processed) is returned
      as that job's status; check it with {!already_exists} and
      {!blob_ready}. Any other HTTP error raises
      [Error.Error.Xrpc_error]. *)
  let upload_video ?host ~token ~did ~name ?(content_type = "video/mp4")
      (bytes : string) : job_status =
    let url = upload_video_url ?host ~did ~name () in
    let headers =
      Cohttp_client.Cohttp_client.create_headers_from_pairs
        (upload_header_pairs ~token ~content_type)
    in
    let status, body =
      Lwt_main.run
        (Cohttp_client.Cohttp_client.post_with_status url bytes headers)
    in
    upload_response ~status body

  (** Poll [get_job_status] until a blob ref or terminal state.
      Optional [get_status] / [sleep] are injectable. *)
  let poll_job_status ?(get_status : (string -> job_status) option)
      ?(sleep : (unit -> unit) option) ?session ?host ~job_id
      ?(max_attempts = 60) () : job_status =
    let get =
      match get_status with
      | Some f -> f
      | None -> fun id -> get_job_status ?session ?host ~job_id:id ()
    in
    let rest =
      match sleep with Some f -> f | None -> fun () -> Unix.sleepf 1.0
    in
    let rec loop attempt =
      let st = get job_id in
      if blob_ready st || is_terminal st || attempt >= max_attempts then st
      else (
        rest ();
        loop (attempt + 1))
    in
    loop 1

  (** Return [st] if it already has a blob ref; otherwise poll
      [st.job_id] via [poll_job_status]. *)
  let ensure_blob ?get_status ?sleep ?session ?host (st : job_status) :
      job_status =
    if blob_ready st then st
    else if st.job_id = "" then st
    else poll_job_status ?get_status ?sleep ?session ?host ~job_id:st.job_id ()

  (** JSON [width] / [height] for [app.bsky.embed.video] aspectRatio. *)
  let aspect_ratio_json (ar : aspect_ratio) : Yojson.Safe.t =
    `Assoc [ ("width", `Int ar.width); ("height", `Int ar.height) ]

  (** [app.bsky.embed.video] JSON. [video] is a blob ref; optional
      [alt] / [aspect_ratio] / [presentation] map to the lexicon. *)
  let video_embed_json ~video ?alt ?aspect_ratio ?presentation () :
      Yojson.Safe.t =
    let fields =
      [ ("$type", `String "app.bsky.embed.video"); ("video", video) ]
      @ (match alt with Some a -> [ ("alt", `String a) ] | None -> [])
      @ (match aspect_ratio with
        | Some ar -> [ ("aspectRatio", aspect_ratio_json ar) ]
        | None -> [])
      @
      match presentation with
      | Some p -> [ ("presentation", `String p) ]
      | None -> []
    in
    `Assoc fields

  (** [app.bsky.embed.video] as an [Embed.embed] for [Records.post].
      [video] is the job blob ref, not a playlist URL. *)
  let embed_of_blob ?alt ?aspect_ratio ?presentation (video : Yojson.Safe.t) :
      Embed.embed =
    Embed.parse_embed
      (video_embed_json ~video ?alt ?aspect_ratio ?presentation ())

  (** [embed_of_blob] when [st] already has a blob ref. *)
  let embed_of_job ?alt ?aspect_ratio ?presentation (st : job_status) :
      Embed.embed option =
    match st.blob with
    | None -> None
    | Some video -> Some (embed_of_blob ?alt ?aspect_ratio ?presentation video)

  (* Multipart upload — start / part / finish / abort / status.
     Client only; the hosted transcoder still lives on video.bsky.app. *)

  type upload_session = {
    job_id : string;
    part_size_bytes : int;
    part_count : int;
    expires_at : string;
  }

  type part_ack = { part_number : int; size_bytes : int }
  type finish_result = { completed_job_id : string; job_status : job_status }

  type abort_state =
    | Abort_aborted
    | Abort_completed
    | Abort_failed
    | Abort_expired
    | Abort_other of string

  type abort_result = {
    state : abort_state;
    completed_job_id : string option;
    failure_reason : string option;
  }

  type upload_phase =
    | Phase_created
    | Phase_finishing
    | Phase_completed
    | Phase_failed
    | Phase_aborted
    | Phase_expired
    | Phase_other of string

  type upload_status = {
    job_id : string;
    part_size_bytes : int;
    part_count : int;
    received_parts : int list;
    expires_at : string;
    state : upload_phase;
    completed_job_id : string option;
    job_status : job_status option;
    failure_reason : string option;
  }

  let parse_abort_state (s : string) : abort_state =
    match String.lowercase_ascii s with
    | "aborted" -> Abort_aborted
    | "completed" -> Abort_completed
    | "failed" -> Abort_failed
    | "expired" -> Abort_expired
    | other -> Abort_other other

  let parse_upload_phase (s : string) : upload_phase =
    match String.lowercase_ascii s with
    | "created" -> Phase_created
    | "finishing" -> Phase_finishing
    | "completed" -> Phase_completed
    | "failed" -> Phase_failed
    | "aborted" -> Phase_aborted
    | "expired" -> Phase_expired
    | other -> Phase_other other

  let parse_upload_session json : upload_session =
    {
      job_id = Client.string_member json "jobId";
      part_size_bytes = Client.int_member json "partSizeBytes";
      part_count = Client.int_member json "partCount";
      expires_at = Client.string_member json "expiresAt";
    }

  let parse_part_ack json : part_ack =
    {
      part_number = Client.int_member json "partNumber";
      size_bytes = Client.int_member json "sizeBytes";
    }

  let parse_finish_result json : finish_result =
    {
      completed_job_id = Client.string_member json "completedJobId";
      job_status = parse_job_status_response json;
    }

  let parse_abort_result json : abort_result =
    {
      state = parse_abort_state (Client.string_member json "state");
      completed_job_id = Client.string_opt json "completedJobId";
      failure_reason = Client.string_opt json "failureReason";
    }

  let int_list json field =
    List.filter_map
      (function
        | `Int n -> Some n
        | `Intlit s -> ( try Some (int_of_string s) with _ -> None)
        | _ -> None)
      (Client.list_member json field)

  let parse_upload_status json : upload_status =
    {
      job_id = Client.string_member json "jobId";
      part_size_bytes = Client.int_member json "partSizeBytes";
      part_count = Client.int_member json "partCount";
      received_parts = int_list json "receivedParts";
      expires_at = Client.string_member json "expiresAt";
      state = parse_upload_phase (Client.string_member json "state");
      completed_job_id = Client.string_opt json "completedJobId";
      job_status =
        (match Yojson.Safe.Util.member "jobStatus" json with
        | `Assoc _ as st -> Some (parse_job_status st)
        | _ -> None);
      failure_reason = Client.string_opt json "failureReason";
    }

  (** JSON body for [app.bsky.video.startUpload] (multipart session).
      [size_bytes] and [mime_type] are required; optional [name] /
      [duration_ms] / [width] / [height] map to the lexicon. Client
      request body only. *)
  let start_upload_body ~size_bytes ~mime_type ?name ?duration_ms ?width ?height
      () : Yojson.Safe.t =
    let fields =
      [ ("sizeBytes", `Int size_bytes); ("mimeType", `String mime_type) ]
      @ (match name with Some n -> [ ("name", `String n) ] | None -> [])
      @ (match duration_ms with
        | Some n -> [ ("durationMs", `Int n) ]
        | None -> [])
      @ (match width with Some n -> [ ("width", `Int n) ] | None -> [])
      @ match height with Some n -> [ ("height", `Int n) ] | None -> []
    in
    `Assoc fields

  let job_id_body ~job_id : Yojson.Safe.t = `Assoc [ ("jobId", `String job_id) ]

  let bearer_extra ?token () =
    match token with
    | Some t -> [ ("Authorization", "Bearer " ^ t) ]
    | None -> []

  (** Start a multipart session via [app.bsky.video.startUpload].
      Client helper only — the hosted transcoder stays on
      [video.bsky.app]. *)
  let start_upload ?session ?host ?token ~size_bytes ~mime_type ?name
      ?duration_ms ?width ?height () : upload_session =
    Client.post_json ?session ~host:(video_host ?host ())
      ~extra:(bearer_extra ?token ()) "app.bsky.video.startUpload"
      (Yojson.Safe.to_string
         (start_upload_body ~size_bytes ~mime_type ?name ?duration_ms ?width
            ?height ()))
    |> parse_upload_session

  let upload_part_url ?host ~job_id ~part_number () =
    let base =
      Client.nsid_url ~host:(video_host ?host ()) "app.bsky.video.uploadPart"
    in
    let qs =
      Cohttp_client.Cohttp_client.create_body_from_pairs
        [ ("jobId", job_id); ("partNumber", string_of_int part_number) ]
    in
    if qs = "" then base else base ^ "?" ^ qs

  (** POST one part via [app.bsky.video.uploadPart]. Hosted video
      service; client part upload only. *)
  let upload_part ?host ~token ~job_id ~part_number
      ?(content_type = "application/octet-stream") (bytes : string) : part_ack =
    let url = upload_part_url ?host ~job_id ~part_number () in
    let headers =
      Cohttp_client.Cohttp_client.create_headers_from_pairs
        (upload_header_pairs ~token ~content_type)
    in
    let body =
      Lwt_main.run (Cohttp_client.Cohttp_client.post_ok url bytes headers)
    in
    parse_part_ack (Yojson.Safe.from_string body)

  (** Finish a multipart session via [app.bsky.video.finishUpload].
      Hosted video service; client helper only. *)
  let finish_upload ?session ?host ?token ~job_id () : finish_result =
    Client.post_json ?session ~host:(video_host ?host ())
      ~extra:(bearer_extra ?token ()) "app.bsky.video.finishUpload"
      (Yojson.Safe.to_string (job_id_body ~job_id))
    |> parse_finish_result

  (** Abort a multipart session via [app.bsky.video.abortUpload].
      Hosted video service; client helper only. *)
  let abort_upload ?session ?host ?token ~job_id () : abort_result =
    Client.post_json ?session ~host:(video_host ?host ())
      ~extra:(bearer_extra ?token ()) "app.bsky.video.abortUpload"
      (Yojson.Safe.to_string (job_id_body ~job_id))
    |> parse_abort_result

  (** Multipart session status via [app.bsky.video.getUploadStatus].
      Hosted video service; client poll only. Shares
      [get_upload_status_body]. *)
  let get_upload_status ?session ?host ?token ~job_id () : upload_status =
    Client.get_json ?session ~host:(video_host ?host ())
      ~extra:(bearer_extra ?token ()) "app.bsky.video.getUploadStatus"
      (get_upload_status_body ~job_id ())
    |> parse_upload_status

  (** Expected byte size for [part_number] in [sess], or [None] if out
      of range. Without [total_bytes] the last part is reported as
      [part_size_bytes]; use [part_slice] when the file size is known. *)
  let expected_part_size (sess : upload_session) ~part_number : int option =
    if part_number < 1 || part_number > sess.part_count then None
    else Some sess.part_size_bytes

  (** Byte [offset] and [length] for 1-based [part_number] given
      [total_bytes]. The last part may be shorter. *)
  let part_slice ~total_bytes (sess : upload_session) ~part_number :
      (int * int) option =
    if part_number < 1 || part_number > sess.part_count || total_bytes < 0 then
      None
    else
      let offset = (part_number - 1) * sess.part_size_bytes in
      if offset >= total_bytes then None
      else
        let remaining = total_bytes - offset in
        let len =
          if part_number = sess.part_count then remaining
          else min sess.part_size_bytes remaining
        in
        Some (offset, len)

  (** 1-based part numbers not yet in [st.received_parts]. *)
  let missing_parts (st : upload_status) : int list =
    let rec loop i acc =
      if i > st.part_count then List.rev acc
      else if List.mem i st.received_parts then loop (i + 1) acc
      else loop (i + 1) (i :: acc)
    in
    loop 1 []
end
