open Auth
open Cid
open Did_plc
open Did_web
open Syntax
open Base64url
open Space_commit
open Space_mac
open Space_credential
open Space_sync

(** [com.atproto.space.*], [com.atproto.memberspace.*], and
    [com.atproto.managedspace.*] clients ({e experimental}), as merged in
    {{:https://github.com/bluesky-social/atproto/pull/6031}bluesky-social/atproto#6031}.

    Requests are routed as in the reference [@atproto/lex-space] client:

    {v
    | Request                                   | Sent to               | Authenticated with            |
    |-------------------------------------------|-----------------------|-------------------------------|
    | Space management, writes ({!pds})         | the user's PDS        | the user's session            |
    | The user's own repo ({!open_client})      | the user's PDS        | the user's session            |
    | Another account's repo (repo=)            | that account's PDS    | space credential, aud = repo  |
    | The space as a whole ([list_writers])     | the space host        | space credential, aud = space |
    | authorizeSpaceSync                        | the space host        | delegation token in the body  |
    v}

    [get_latest_commit], [get_repo], and [list_repo_ops] ask for a MAC
    ({!Space_mac}) under a fresh key share per attempt and verify it, as
    does [get_record] for another account's repo; a failed verification is
    retried once with the author's [#atproto_kem] key resolved again, then
    raises [Space_sync.Verification_error]. [list_records] is not covered
    by a MAC (as upstream). A request rejected with HTTP 401 is retried
    once with a renewed credential, the host resolved again.

    This is a client. It does not run a PDS, a space host, or a
    notification endpoint; body builders and parsers for the methods a
    syncer or managing app serves ([confirmRegistration],
    [notifySpaceUpdate], [checkAccess]) are provided for applications
    that do. *)
module Space_xrpc : sig
  (** {1 NSIDs} *)

  val create_space_nsid : string
  val get_space_nsid : string
  val update_space_nsid : string
  val delete_space_nsid : string
  val list_spaces_nsid : string
  val get_delegation_token_nsid : string
  val authorize_space_sync_nsid : string
  val confirm_registration_nsid : string
  val create_record_nsid : string
  val put_record_nsid : string
  val delete_record_nsid : string
  val apply_writes_nsid : string
  val clear_records_nsid : string
  val get_record_nsid : string
  val list_records_nsid : string
  val get_blob_nsid : string
  val list_blobs_nsid : string
  val get_latest_commit_nsid : string
  val get_repo_nsid : string
  val list_repo_ops_nsid : string
  val list_writers_nsid : string
  val remove_writer_nsid : string
  val notify_repo_update_nsid : string
  val notify_space_update_nsid : string
  val notify_credentials_revoked_nsid : string
  val import_repo_nsid : string
  val import_space_meta_nsid : string
  val export_space_meta_nsid : string
  val space_policy_nsid : string
  val memberspace_list_members_nsid : string
  val memberspace_put_members_nsid : string
  val memberspace_remove_members_nsid : string
  val memberspace_member_nsid : string
  val managedspace_check_access_nsid : string
  val reserve_kem_key_nsid : string

  val all_nsids : string list
  (** Every NSID above (the spaces lexicons of #6031 plus
      [com.atproto.server.reserveKemKey]). *)

  val star_media_type : string
  (** [application/vnd.dasl.star]. *)

  (** {1 Transport} *)

  exception Xrpc_error of int * string * string option
  (** HTTP status, XRPC [error] name, [message]. *)

  exception Invalid of string

  type response = {
    status : int;
    headers : (string * string) list;
    body : string;
  }

  type transport =
    meth:string ->
    url:string ->
    headers:(string * string) list ->
    body:string option ->
    response

  val cohttp_transport : transport
  (** Blocking HTTP(S) via cohttp-lwt-unix. *)

  type resolver = {
    pds_of : refresh:bool -> string -> string;
        (** DID -> PDS origin ([https://...]). *)
    kem_key_of : refresh:bool -> string -> string;
        (** DID -> [#atproto_kem] did:key; raises
            {!Space_mac.Space_mac.Kem_error} if the document has none. *)
  }
  (** [~refresh:true] must bypass any cache: it is passed when a
      credential is renewed, when a KEM key is missing, and when a MAC
      fails verification (the key may have been rotated). *)

  val default_resolver :
    ?plc_directory:string -> ?max_age:float -> unit -> resolver
  (** did:plc (PLC directory, [PLC_ORIGIN]) and did:web resolution. DID
      documents are cached per resolver for [max_age] seconds (default
      600). *)

  type pds = {
    origin : string;
    did : string option;  (** The authenticated account, if any. *)
    auth : meth:string -> url:string -> (string * string) list;
  }
  (** The user's PDS and how to authenticate to it. *)

  val pds_of_session : Auth.session -> pds

  val pds_with_bearer : origin:string -> ?did:string -> string -> pds
  (** [did] is the token's account, needed by {!open_client}. *)

  val pds_anonymous : origin:string -> pds
  (** No credentials (e.g. {!reserve_kem_key}). *)

  val xrpc_url : string -> string -> (string * string) list -> string
  (** [xrpc_url origin nsid query]. *)

  (** {1 Policies} *)

  val personalspace_policy : unit -> Yojson.Safe.t

  val memberspace_policy :
    ?public_read:bool ->
    ?public_write:bool ->
    ?allowed_apps:string list ->
    ?publish_policy:bool ->
    ?publish_members:bool ->
    unit ->
    Yojson.Safe.t

  val managedspace_policy :
    managing_app:string -> ?publish_policy:bool -> unit -> Yojson.Safe.t

  val policy_type : Yojson.Safe.t -> string option
  (** The policy's [$type]. *)

  type member = { did : string; read : bool; write : bool }

  val member_to_json : member -> Yojson.Safe.t
  val member_of_json : Yojson.Safe.t -> member

  (** {1 Bodies and parsers} *)

  type write =
    | Create of {
        collection : string;
        rkey : string option;
        value : Yojson.Safe.t;
      }
    | Update of { collection : string; rkey : string; value : Yojson.Safe.t }
    | Delete of { collection : string; rkey : string }

  val create_space_body :
    space_type:string ->
    ?skey:string ->
    policy:Yojson.Safe.t ->
    unit ->
    Yojson.Safe.t

  val update_space_body : space:string -> policy:Yojson.Safe.t -> Yojson.Safe.t
  val space_body : space:string -> Yojson.Safe.t

  val list_spaces_query :
    ?space_did:string ->
    ?space_type:string ->
    ?limit:int ->
    ?cursor:string ->
    unit ->
    (string * string) list

  val create_record_body :
    space:string ->
    repo:string ->
    collection:string ->
    ?rkey:string ->
    ?validate:bool ->
    record:Yojson.Safe.t ->
    unit ->
    Yojson.Safe.t

  val put_record_body :
    space:string ->
    repo:string ->
    collection:string ->
    rkey:string ->
    ?validate:bool ->
    record:Yojson.Safe.t ->
    unit ->
    Yojson.Safe.t

  val delete_record_body :
    space:string ->
    repo:string ->
    collection:string ->
    rkey:string ->
    Yojson.Safe.t

  val apply_writes_body :
    space:string -> repo:string -> ?validate:bool -> write list -> Yojson.Safe.t

  val clear_records_body : space:string -> repo:string -> Yojson.Safe.t
  val remove_writer_body : space:string -> repo:string -> Yojson.Safe.t

  val record_query :
    space:string ->
    repo:string ->
    collection:string ->
    rkey:string ->
    (string * string) list

  val list_records_query :
    space:string ->
    repo:string ->
    ?collection:string ->
    ?limit:int ->
    ?cursor:string ->
    ?exclude_values:bool ->
    unit ->
    (string * string) list

  val list_repo_ops_query :
    space:string ->
    repo:string ->
    ?since:string ->
    ?limit:int ->
    ?cursor:string ->
    ?exclude_values:bool ->
    unit ->
    (string * string) list

  val list_writers_query :
    space:string ->
    ?limit:int ->
    ?cursor:string ->
    unit ->
    (string * string) list

  type notify = { endpoint : string; token : string }

  val authorize_space_sync_body :
    space:string ->
    credential_key:string ->
    ?delegation_token:string ->
    ?client_attestation:string ->
    ?notify:notify ->
    unit ->
    Yojson.Safe.t

  val put_members_body : space:string -> member list -> Yojson.Safe.t
  val remove_members_body : space:string -> string list -> Yojson.Safe.t

  val notify_repo_update_body :
    space:string ->
    repo:string ->
    repo_rev:string ->
    data:string ->
    Yojson.Safe.t

  val notify_credentials_revoked_body :
    space:string -> string list -> Yojson.Safe.t

  val check_access_query :
    space:string ->
    ?repo:string ->
    ?client_id:string ->
    unit ->
    (string * string) list

  val parse_check_access_query :
    (string * string) list -> string * string option * string option
  (** [(space, repo, client_id)] of a [checkAccess] call your managing app
      receives. *)

  val check_access_response : read:bool -> write:bool -> Yojson.Safe.t

  val parse_check_access : Yojson.Safe.t -> bool * bool
  (** [(read, write)]. *)

  type space_view = {
    space : string;
    repo_rev : string option;
    data : string option;
    space_rev : string option;
  }

  val parse_list_spaces : Yojson.Safe.t -> space_view list * string option

  type writer_update =
    | Repo_write of {
        repo : string;
        repo_rev : string;
        data : string;
        space_rev : string;
        prev_space_rev : string option;
      }
    | Repo_removed of {
        repo : string;
        space_rev : string;
        prev_space_rev : string option;
      }

  val parse_writer_update : Yojson.Safe.t -> writer_update

  type space_update =
    | Writer of writer_update
    | Space_deleted
    | Registration_expired of string  (** [spaceRev] *)
    | Unknown_update of string
        (** An update [$type] this version does not know (the union is
            open); ignore it. *)

  type notification = {
    notify_space : string;
    notify_token : string;
    update : space_update;
  }

  val parse_notify_space_update : Yojson.Safe.t -> notification
  (** Body of a [notifySpaceUpdate] call your endpoint receives. *)

  val parse_confirm_registration : Yojson.Safe.t -> string * string * string
  (** [(space, token, challenge)] from a [confirmRegistration] call. *)

  val confirm_registration_response : challenge:string -> Yojson.Safe.t

  type write_result = {
    uri : string;
    cid : string;
    validation_status : string option;  (** [valid] or [unknown]. *)
  }

  val parse_write_result : Yojson.Safe.t -> write_result

  type applied = Created of write_result | Updated of write_result | Deleted

  val parse_apply_writes : Yojson.Safe.t -> applied list
  (** One result per write, in order. *)

  type listed_record = {
    collection : string;
    rkey : string;
    cid : string;
    value : Yojson.Safe.t option;
  }

  val parse_list_records : Yojson.Safe.t -> listed_record list * string option

  (** {1 The user's PDS (session)} *)

  val create_space :
    ?transport:transport ->
    pds ->
    space_type:string ->
    ?skey:string ->
    policy:Yojson.Safe.t ->
    unit ->
    string
  (** Returns the new space ref. *)

  val get_space : ?transport:transport -> pds -> space:string -> Yojson.Safe.t
  (** The policy. *)

  val update_space :
    ?transport:transport -> pds -> space:string -> policy:Yojson.Safe.t -> unit
  (** Replaces the policy wholesale; a policy of another [$type] migrates
      the space, discarding the previous policy's state. *)

  val update_policy :
    ?transport:transport ->
    pds ->
    space:string ->
    ?expected_type:string ->
    (Yojson.Safe.t -> Yojson.Safe.t) ->
    Yojson.Safe.t
  (** Read the current policy, apply [f], and write the result back under
      the same [$type] (as upstream [updatePolicy]); returns it. Raises
      [Invalid] if the policy is not of [expected_type], or if [f] changes
      its [$type]. There is no compare-and-swap on the host. *)

  val delete_space : ?transport:transport -> pds -> space:string -> unit

  val list_spaces :
    ?transport:transport ->
    pds ->
    ?space_did:string ->
    ?space_type:string ->
    ?limit:int ->
    ?cursor:string ->
    unit ->
    space_view list * string option

  val get_delegation_token :
    ?transport:transport -> pds -> space:string -> string
  (** A single-use token (60 s) to exchange for a space credential. *)

  val delegation_token_provider :
    ?transport:transport -> pds -> string -> string option
  (** For [open_reader ~delegation_token]: a fresh token per
      authorization. *)

  val client_attestation_provider :
    sign:Space_credential.signer ->
    client_id:string ->
    ?kid:string ->
    unit ->
    aud:string ->
    string option
  (** For [~client_attestation]: a fresh attestation per authorization,
      for spaces that only grant access to specific apps. *)

  val create_record :
    ?transport:transport ->
    pds ->
    space:string ->
    repo:string ->
    collection:string ->
    ?rkey:string ->
    ?validate:bool ->
    record:Yojson.Safe.t ->
    unit ->
    write_result

  val put_record :
    ?transport:transport ->
    pds ->
    space:string ->
    repo:string ->
    collection:string ->
    rkey:string ->
    ?validate:bool ->
    record:Yojson.Safe.t ->
    unit ->
    write_result

  val delete_record :
    ?transport:transport ->
    pds ->
    space:string ->
    repo:string ->
    collection:string ->
    rkey:string ->
    unit

  val apply_writes :
    ?transport:transport ->
    pds ->
    space:string ->
    repo:string ->
    ?validate:bool ->
    write list ->
    applied list

  val clear_records :
    ?transport:transport -> pds -> space:string -> repo:string -> unit

  val get_own_record :
    ?transport:transport ->
    pds ->
    space:string ->
    repo:string ->
    collection:string ->
    rkey:string ->
    Yojson.Safe.t
  (** Own-repo read with the session (no MAC). *)

  val list_own_records :
    ?transport:transport ->
    pds ->
    space:string ->
    repo:string ->
    ?collection:string ->
    ?limit:int ->
    ?cursor:string ->
    ?exclude_values:bool ->
    unit ->
    listed_record list * string option

  val remove_writer :
    ?transport:transport -> pds -> space:string -> repo:string -> unit

  val export_space_meta :
    ?transport:transport -> pds -> space:string -> Space_sync.meta_archive

  val import_space_meta : ?transport:transport -> pds -> string -> unit
  (** STAR bytes from {!Space_sync.Space_sync.write_space_meta}. *)

  val import_repo : ?transport:transport -> pds -> string -> unit
  (** STAR bytes from {!Space_sync.Space_sync.write_repo}. *)

  val list_members :
    ?transport:transport ->
    pds ->
    space:string ->
    ?limit:int ->
    ?cursor:string ->
    unit ->
    member list * string option

  val put_members :
    ?transport:transport -> pds -> space:string -> member list -> unit

  val remove_members :
    ?transport:transport -> pds -> space:string -> string list -> unit

  val reserve_kem_key :
    ?transport:transport -> pds -> ?did:string -> unit -> string
  (** A KEM key the PDS holds for an account about to be created or
      migrated, to put in its DID document as [#atproto_kem]. *)

  (** {1 Reader and client (space credential)} *)

  type reader

  val open_reader :
    ?transport:transport ->
    ?resolver:resolver ->
    ?delegation_token:(string -> string option) ->
    ?client_attestation:(aud:string -> string option) ->
    ?notify:(string -> notify option) ->
    string ->
    reader
  (** A reader for the space ref [space]. Providers get the space ref
      ([client_attestation] gets the space host's [aud]) and are called
      for every authorization. [delegation_token] usually is
      {!delegation_token_provider}; omit it for publicly readable spaces.
      No request is made until a method needs the credential. *)

  val open_client :
    ?transport:transport ->
    ?resolver:resolver ->
    ?client_attestation:(aud:string -> string option) ->
    ?notify:(string -> notify option) ->
    pds ->
    string ->
    reader
  (** A reader for the user of [pds] (which must carry [did]), as
      upstream [SpaceClient]: requests for their own repo go to their PDS
      with the session ([get_record] and [list_records] without a MAC;
      commits, [get_repo], and [list_repo_ops] still verified), and
      delegation tokens come from {!delegation_token_provider}. Raises
      [Invalid] if [pds.did] is [None]. *)

  val reader_space : reader -> string

  val authorize : ?renew:bool -> reader -> Space_credential.held
  (** Obtain (or renew) the space credential via [authorizeSpaceSync];
      registers [notify] if given. Otherwise obtained on first use: call
      this to check early that the space grants access. Raises
      [Xrpc_error] (e.g. [SpaceNotFound], [AppNotAuthorized], or
      [SpaceDeleted], which also drops the held credential). *)

  val list_writers :
    reader ->
    ?limit:int ->
    ?cursor:string ->
    unit ->
    writer_update list * string option
  (** One page; entries of a kind this version does not know are
      skipped. *)

  val writers : reader -> ?cursor:string -> unit -> writer_update list
  (** Every page from [cursor] (a [spaceRev], exclusive), in ascending
      [spaceRev] order. A repo updated while listing may appear twice; its
      last entry is current. Removals may be forgotten after 72 hours, so
      with an older cursor list from the start instead. *)

  val get_record :
    reader ->
    repo:string ->
    collection:string ->
    rkey:string ->
    string * Yojson.Safe.t
  (** [(cid, value)]; MAC- and CID-verified for another account's repo. *)

  val list_records :
    reader ->
    repo:string ->
    ?collection:string ->
    ?limit:int ->
    ?cursor:string ->
    ?exclude_values:bool ->
    unit ->
    listed_record list * string option

  val records :
    reader ->
    repo:string ->
    ?collection:string ->
    ?exclude_values:bool ->
    unit ->
    listed_record list
  (** Every page of {!list_records}. *)

  val get_latest_commit : reader -> repo:string -> Space_commit.t

  val get_repo :
    reader -> repo:string -> Space_commit.t * Space_sync.record list

  val list_repo_ops :
    reader ->
    repo:string ->
    ?since:string ->
    ?limit:int ->
    ?cursor:string ->
    ?exclude_values:bool ->
    unit ->
    Space_sync.op_entry list * Space_commit.t * string option

  val sync_repo :
    reader ->
    repo:string ->
    head:Space_sync.head ->
    lookup:(string -> string -> Cid.t option) ->
    Space_sync.changes
  (** Apply every [listRepoOps] page since [head], then fetch (verified)
      values the log omitted. Raises [Space_sync.Repo_gap] or
      [Space_sync.Verification_error]. *)

  type snapshot = {
    commit : Space_commit.t;
    records : Space_sync.record list;
    head : Space_sync.head;  (** To {!sync_repo} from later. *)
  }

  val repo_snapshot : reader -> repo:string -> snapshot
  (** {!get_repo} and the state to sync it from. *)

  type pull =
    | Changes of Space_sync.changes
    | Snapshot of snapshot
    | Empty  (** The host does not have the repo. *)

  val pull_repo :
    reader ->
    repo:string ->
    ?head:Space_sync.head ->
    lookup:(string -> string -> Cid.t option) ->
    unit ->
    pull
  (** Incremental from [head] when possible, else a full verified copy
      (on a gap or a failed verification). Raises [Space_sync.Repo_gap]
      if the copy is older than [head]. *)

  val all_records : reader -> (string * Space_sync.record) list
  (** [(repo, record)] for every repo in the writer set, each fetched in
      full and verified. Removed repos and unavailable ones
      ([RepoNotFound], [RepoTakendown], [RepoSuspended],
      [RepoDeactivated]) are skipped. *)

  val get_blob : reader -> repo:string -> cid:string -> string
  (** Blob bytes, checked against [cid]. Raises [Invalid] unless [cid] is
      a raw CID, [Space_sync.Verification_error] on a mismatch. *)

  val list_blobs :
    reader ->
    repo:string ->
    ?limit:int ->
    ?cursor:string ->
    unit ->
    string list * string option
end = struct
  let create_space_nsid = "com.atproto.space.createSpace"
  let get_space_nsid = "com.atproto.space.getSpace"
  let update_space_nsid = "com.atproto.space.updateSpace"
  let delete_space_nsid = "com.atproto.space.deleteSpace"
  let list_spaces_nsid = "com.atproto.space.listSpaces"
  let get_delegation_token_nsid = "com.atproto.space.getDelegationToken"
  let authorize_space_sync_nsid = "com.atproto.space.authorizeSpaceSync"
  let confirm_registration_nsid = "com.atproto.space.confirmRegistration"
  let create_record_nsid = "com.atproto.space.createRecord"
  let put_record_nsid = "com.atproto.space.putRecord"
  let delete_record_nsid = "com.atproto.space.deleteRecord"
  let apply_writes_nsid = "com.atproto.space.applyWrites"
  let clear_records_nsid = "com.atproto.space.clearRecords"
  let get_record_nsid = "com.atproto.space.getRecord"
  let list_records_nsid = "com.atproto.space.listRecords"
  let get_blob_nsid = "com.atproto.space.getBlob"
  let list_blobs_nsid = "com.atproto.space.listBlobs"
  let get_latest_commit_nsid = "com.atproto.space.getLatestCommit"
  let get_repo_nsid = "com.atproto.space.getRepo"
  let list_repo_ops_nsid = "com.atproto.space.listRepoOps"
  let list_writers_nsid = "com.atproto.space.listWriters"
  let remove_writer_nsid = "com.atproto.space.removeWriter"
  let notify_repo_update_nsid = "com.atproto.space.notifyRepoUpdate"
  let notify_space_update_nsid = "com.atproto.space.notifySpaceUpdate"

  let notify_credentials_revoked_nsid =
    "com.atproto.space.notifyCredentialsRevoked"

  let import_repo_nsid = "com.atproto.space.importRepo"
  let import_space_meta_nsid = "com.atproto.space.importSpaceMeta"
  let export_space_meta_nsid = "com.atproto.space.exportSpaceMeta"
  let space_policy_nsid = "com.atproto.space.policy"
  let memberspace_list_members_nsid = "com.atproto.memberspace.listMembers"
  let memberspace_put_members_nsid = "com.atproto.memberspace.putMembers"
  let memberspace_remove_members_nsid = "com.atproto.memberspace.removeMembers"
  let memberspace_member_nsid = "com.atproto.memberspace.member"
  let managedspace_check_access_nsid = "com.atproto.managedspace.checkAccess"
  let reserve_kem_key_nsid = "com.atproto.server.reserveKemKey"

  let all_nsids =
    [
      create_space_nsid;
      get_space_nsid;
      update_space_nsid;
      delete_space_nsid;
      list_spaces_nsid;
      get_delegation_token_nsid;
      authorize_space_sync_nsid;
      confirm_registration_nsid;
      create_record_nsid;
      put_record_nsid;
      delete_record_nsid;
      apply_writes_nsid;
      clear_records_nsid;
      get_record_nsid;
      list_records_nsid;
      get_blob_nsid;
      list_blobs_nsid;
      get_latest_commit_nsid;
      get_repo_nsid;
      list_repo_ops_nsid;
      list_writers_nsid;
      remove_writer_nsid;
      notify_repo_update_nsid;
      notify_space_update_nsid;
      notify_credentials_revoked_nsid;
      import_repo_nsid;
      import_space_meta_nsid;
      export_space_meta_nsid;
      space_policy_nsid;
      memberspace_list_members_nsid;
      memberspace_put_members_nsid;
      memberspace_remove_members_nsid;
      memberspace_member_nsid;
      managedspace_check_access_nsid;
      reserve_kem_key_nsid;
    ]

  let star_media_type = "application/vnd.dasl.star"

  (* ---- Transport ---- *)

  exception Xrpc_error of int * string * string option
  exception Invalid of string

  let fail msg = raise (Invalid msg)

  type response = {
    status : int;
    headers : (string * string) list;
    body : string;
  }

  type transport =
    meth:string ->
    url:string ->
    headers:(string * string) list ->
    body:string option ->
    response

  let cohttp_transport ~meth ~url ~headers ~body =
    let open Lwt.Infix in
    let meth = Cohttp.Code.method_of_string meth in
    let headers = Cohttp.Header.of_list headers in
    let body = Option.map Cohttp_lwt.Body.of_string body in
    Lwt_main.run
      ( Cohttp_client.Cohttp_client.limited url @@ fun () ->
        Cohttp_lwt_unix.Client.call ~headers ?body meth (Uri.of_string url)
        >>= fun (resp, rbody) ->
        Cohttp_lwt.Body.to_string rbody >|= fun body ->
        {
          status = Cohttp.Code.code_of_status (Cohttp.Response.status resp);
          headers = Cohttp.Header.to_list (Cohttp.Response.headers resp);
          body;
        } )

  type resolver = {
    pds_of : refresh:bool -> string -> string;
    kem_key_of : refresh:bool -> string -> string;
  }

  let resolve_document ?plc_directory did =
    if Did_plc.is_plc_did did then Did_plc.resolve ?directory:plc_directory did
    else if Did_web.is_web_did did then Did_web.resolve did
    else fail ("unsupported DID method: " ^ did)

  let default_resolver ?plc_directory ?(max_age = 600.) () =
    let cache = Hashtbl.create 16 in
    let document ~refresh did =
      let now = Unix.gettimeofday () in
      match Hashtbl.find_opt cache did with
      | Some (at, doc) when (not refresh) && now -. at < max_age -> doc
      | _ ->
          let doc = resolve_document ?plc_directory did in
          Hashtbl.replace cache did (now, doc);
          doc
    in
    {
      pds_of =
        (fun ~refresh did ->
          match Did_plc.pds_endpoint (document ~refresh did) with
          | Some e -> e
          | None -> fail ("no #atproto_pds service for " ^ did));
      kem_key_of =
        (fun ~refresh did ->
          match Did_plc.kem_key (document ~refresh did) with
          | Some k -> k
          | None ->
              raise
                (Space_mac.Kem_error (did ^ " has no valid #atproto_kem key")));
    }

  type pds = {
    origin : string;
    did : string option;
    auth : meth:string -> url:string -> (string * string) list;
  }

  let pds_of_session (s : Auth.session) =
    {
      origin = Auth.origin_of_host s.atp_host;
      did = Some s.auth.did;
      auth = (fun ~meth:_ ~url:_ -> [ Auth.bearer_token_from_session s ]);
    }

  let pds_with_bearer ~origin ?did token =
    {
      origin;
      did;
      auth = (fun ~meth:_ ~url:_ -> [ ("Authorization", "Bearer " ^ token) ]);
    }

  let pds_anonymous ~origin =
    { origin; did = None; auth = (fun ~meth:_ ~url:_ -> []) }

  let strip_slash s =
    if s <> "" && s.[String.length s - 1] = '/' then
      String.sub s 0 (String.length s - 1)
    else s

  (* Percent-encode everything but RFC 3986 unreserved characters, so
     space refs and URIs ([:], [/]) travel as URLSearchParams sends them. *)
  let query_encode s =
    let b = Buffer.create (String.length s * 3) in
    String.iter
      (fun c ->
        match c with
        | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '.' | '_' | '~' ->
            Buffer.add_char b c
        | c -> Buffer.add_string b (Printf.sprintf "%%%02X" (Char.code c)))
      s;
    Buffer.contents b

  let xrpc_url origin nsid query =
    let base = strip_slash origin ^ "/xrpc/" ^ nsid in
    match query with
    | [] -> base
    | q ->
        base ^ "?"
        ^ String.concat "&"
            (List.map (fun (k, v) -> query_encode k ^ "=" ^ query_encode v) q)

  let raise_for_status (r : response) =
    if r.status < 200 || r.status >= 300 then
      let err, msg =
        try
          let j = Yojson.Safe.from_string r.body in
          let s k =
            match Yojson.Safe.Util.member k j with
            | `String v -> Some v
            | _ -> None
          in
          (Option.value (s "error") ~default:"Unknown", s "message")
        with _ -> ("Unknown", if r.body = "" then None else Some r.body)
      in
      raise (Xrpc_error (r.status, err, msg))

  let json_of (r : response) =
    let b = String.trim r.body in
    if b = "" then `Assoc []
    else try Yojson.Safe.from_string b with _ -> fail "invalid JSON response"

  let request ?(transport = cohttp_transport) ~meth ~url ~headers ?body
      ?(content_type = "application/json") () =
    let headers =
      match body with
      | Some _
        when not
               (List.exists
                  (fun (k, _) -> String.lowercase_ascii k = "content-type")
                  headers) ->
          ("Content-Type", content_type) :: headers
      | _ -> headers
    in
    let r = transport ~meth ~url ~headers ~body in
    raise_for_status r;
    r

  (* ---- Policies / members ---- *)

  let opt_bool k = function Some b -> [ (k, `Bool b) ] | None -> []
  let opt_str k = function Some s -> [ (k, `String s) ] | None -> []
  let opt_int k = function Some n -> [ (k, string_of_int n) ] | None -> []
  let opt_q k = function Some s -> [ (k, s) ] | None -> []
  let opt_qb k = function Some b -> [ (k, string_of_bool b) ] | None -> []

  let personalspace_policy () =
    `Assoc [ ("$type", `String "com.atproto.personalspace.policy") ]

  let memberspace_policy ?public_read ?public_write ?allowed_apps
      ?publish_policy ?publish_members () =
    `Assoc
      ([ ("$type", `String "com.atproto.memberspace.policy") ]
      @ opt_bool "publicRead" public_read
      @ opt_bool "publicWrite" public_write
      @ (match allowed_apps with
        | Some apps ->
            [ ("allowedApps", `List (List.map (fun a -> `String a) apps)) ]
        | None -> [])
      @ opt_bool "publishPolicy" publish_policy
      @ opt_bool "publishMembers" publish_members)

  let managedspace_policy ~managing_app ?publish_policy () =
    `Assoc
      ([
         ("$type", `String "com.atproto.managedspace.policy");
         ("managingApp", `String managing_app);
       ]
      @ opt_bool "publishPolicy" publish_policy)

  let policy_type = function
    | `Assoc fs -> (
        match List.assoc_opt "$type" fs with
        | Some (`String t) -> Some t
        | _ -> None)
    | _ -> None

  type member = { did : string; read : bool; write : bool }

  let member_to_json m =
    `Assoc
      [
        ("did", `String m.did); ("read", `Bool m.read); ("write", `Bool m.write);
      ]

  let member_of_json j =
    let open Yojson.Safe.Util in
    try
      {
        did = to_string (member "did" j);
        read = to_bool (member "read" j);
        write = to_bool (member "write" j);
      }
    with Type_error (m, _) -> fail ("invalid member: " ^ m)

  (* ---- Bodies ---- *)

  type write =
    | Create of {
        collection : string;
        rkey : string option;
        value : Yojson.Safe.t;
      }
    | Update of { collection : string; rkey : string; value : Yojson.Safe.t }
    | Delete of { collection : string; rkey : string }

  let ensure_space s =
    if not (At_uri.Space.is_space_ref s) then fail ("not a space ref: " ^ s)

  let ensure_did label d =
    if not (Syntax.is_valid_did d) then fail (label ^ " must be a DID")

  let ensure_nsid label n =
    if not (Syntax.is_valid_nsid n) then fail (label ^ " must be an NSID")

  let ensure_rkey label k =
    if not (Syntax.is_valid_record_key k) then
      fail (label ^ " must be a record key")

  let create_space_body ~space_type ?skey ~policy () =
    ensure_nsid "spaceType" space_type;
    Option.iter (ensure_rkey "skey") skey;
    `Assoc
      ([ ("spaceType", `String space_type) ]
      @ opt_str "skey" skey
      @ [ ("policy", policy) ])

  let update_space_body ~space ~policy =
    ensure_space space;
    `Assoc [ ("space", `String space); ("policy", policy) ]

  let space_body ~space =
    ensure_space space;
    `Assoc [ ("space", `String space) ]

  let list_spaces_query ?space_did ?space_type ?limit ?cursor () =
    opt_q "spaceDid" space_did
    @ opt_q "spaceType" space_type
    @ opt_int "limit" limit @ opt_q "cursor" cursor

  let repo_fields ~space ~repo =
    ensure_space space;
    ensure_did "repo" repo;
    [ ("space", `String space); ("repo", `String repo) ]

  let create_record_body ~space ~repo ~collection ?rkey ?validate ~record () =
    ensure_nsid "collection" collection;
    Option.iter (ensure_rkey "rkey") rkey;
    `Assoc
      (repo_fields ~space ~repo
      @ [ ("collection", `String collection) ]
      @ opt_str "rkey" rkey
      @ opt_bool "validate" validate
      @ [ ("record", record) ])

  let put_record_body ~space ~repo ~collection ~rkey ?validate ~record () =
    ensure_nsid "collection" collection;
    ensure_rkey "rkey" rkey;
    `Assoc
      (repo_fields ~space ~repo
      @ [ ("collection", `String collection); ("rkey", `String rkey) ]
      @ opt_bool "validate" validate
      @ [ ("record", record) ])

  let delete_record_body ~space ~repo ~collection ~rkey =
    ensure_nsid "collection" collection;
    ensure_rkey "rkey" rkey;
    `Assoc
      (repo_fields ~space ~repo
      @ [ ("collection", `String collection); ("rkey", `String rkey) ])

  let write_to_json = function
    | Create { collection; rkey; value } ->
        `Assoc
          ([
             ("$type", `String (apply_writes_nsid ^ "#create"));
             ("collection", `String collection);
           ]
          @ opt_str "rkey" rkey
          @ [ ("value", value) ])
    | Update { collection; rkey; value } ->
        `Assoc
          [
            ("$type", `String (apply_writes_nsid ^ "#update"));
            ("collection", `String collection);
            ("rkey", `String rkey);
            ("value", value);
          ]
    | Delete { collection; rkey } ->
        `Assoc
          [
            ("$type", `String (apply_writes_nsid ^ "#delete"));
            ("collection", `String collection);
            ("rkey", `String rkey);
          ]

  let apply_writes_body ~space ~repo ?validate writes =
    `Assoc
      (repo_fields ~space ~repo
      @ opt_bool "validate" validate
      @ [ ("writes", `List (List.map write_to_json writes)) ])

  let clear_records_body ~space ~repo = `Assoc (repo_fields ~space ~repo)
  let remove_writer_body ~space ~repo = `Assoc (repo_fields ~space ~repo)

  let record_query ~space ~repo ~collection ~rkey =
    ensure_space space;
    ensure_did "repo" repo;
    ensure_nsid "collection" collection;
    ensure_rkey "rkey" rkey;
    [
      ("space", space);
      ("repo", repo);
      ("collection", collection);
      ("rkey", rkey);
    ]

  let list_records_query ~space ~repo ?collection ?limit ?cursor ?exclude_values
      () =
    ensure_space space;
    ensure_did "repo" repo;
    [ ("space", space); ("repo", repo) ]
    @ opt_q "collection" collection
    @ opt_int "limit" limit @ opt_q "cursor" cursor
    @ opt_qb "excludeValues" exclude_values

  let list_repo_ops_query ~space ~repo ?since ?limit ?cursor ?exclude_values ()
      =
    ensure_space space;
    ensure_did "repo" repo;
    [ ("space", space); ("repo", repo) ]
    @ opt_q "since" since @ opt_int "limit" limit @ opt_q "cursor" cursor
    @ opt_qb "excludeValues" exclude_values

  let list_writers_query ~space ?limit ?cursor () =
    ensure_space space;
    [ ("space", space) ] @ opt_int "limit" limit @ opt_q "cursor" cursor

  type notify = { endpoint : string; token : string }

  let authorize_space_sync_body ~space ~credential_key ?delegation_token
      ?client_attestation ?notify () =
    ensure_space space;
    `Assoc
      ([ ("space", `String space); ("credentialKey", `String credential_key) ]
      @ opt_str "delegationToken" delegation_token
      @ opt_str "clientAttestation" client_attestation
      @
      match notify with
      | Some n ->
          if String.length n.token > 512 then
            fail "notify token must be at most 512 characters";
          [
            ( "notify",
              `Assoc
                [ ("endpoint", `String n.endpoint); ("token", `String n.token) ]
            );
          ]
      | None -> [])

  let put_members_body ~space members =
    ensure_space space;
    if List.length members > 100 then fail "at most 100 members per call";
    `Assoc
      [
        ("space", `String space);
        ("members", `List (List.map member_to_json members));
      ]

  let remove_members_body ~space dids =
    ensure_space space;
    if List.length dids > 100 then fail "at most 100 DIDs per call";
    List.iter (ensure_did "member") dids;
    `Assoc
      [
        ("space", `String space);
        ("dids", `List (List.map (fun d -> `String d) dids));
      ]

  let bytes_json raw =
    `Assoc [ ("$bytes", `String (Base64url.encode_std ~pad:false raw)) ]

  let notify_repo_update_body ~space ~repo ~repo_rev ~data =
    `Assoc
      (repo_fields ~space ~repo
      @ [ ("repoRev", `String repo_rev); ("data", bytes_json data) ])

  let notify_credentials_revoked_body ~space jtis =
    ensure_space space;
    if jtis = [] || List.length jtis > 100 then
      fail "between 1 and 100 credential IDs";
    `Assoc
      [
        ("space", `String space);
        ("credentials", `List (List.map (fun j -> `String j) jtis));
      ]

  let check_access_query ~space ?repo ?client_id () =
    ensure_space space;
    Option.iter (ensure_did "repo") repo;
    [ ("space", space) ] @ opt_q "repo" repo @ opt_q "clientId" client_id

  let parse_check_access_query q =
    let one k =
      match List.filter (fun (k', _) -> k' = k) q with
      | [] -> None
      | [ (_, v) ] -> Some v
      | _ -> fail ("repeated parameter " ^ k)
    in
    let space =
      match one "space" with
      | Some s -> s
      | None -> fail "missing parameter space"
    in
    ensure_space space;
    let repo = one "repo" in
    Option.iter (ensure_did "repo") repo;
    (space, repo, one "clientId")

  let check_access_response ~read ~write =
    `Assoc [ ("read", `Bool read); ("write", `Bool write) ]

  (* ---- Parsers ---- *)

  (* Missing fields are [`Null]; a non-object is invalid. *)
  let field j k =
    match j with
    | `Assoc fs -> (
        match List.assoc_opt k fs with Some v -> v | None -> `Null)
    | _ -> fail ("expected an object with field " ^ k)

  let str_opt j k =
    match field j k with
    | `String s -> Some s
    | `Null -> None
    | _ -> fail ("field " ^ k ^ " must be a string")

  let str j k =
    match str_opt j k with Some s -> s | None -> fail ("missing field " ^ k)

  let bool j k =
    match field j k with
    | `Bool b -> b
    | `Null -> fail ("missing field " ^ k)
    | _ -> fail ("field " ^ k ^ " must be a boolean")

  let bytes_opt j k =
    match field j k with
    | `Assoc [ ("$bytes", `String b) ] -> (
        try Some (Base64url.decode_std b)
        with Failure _ -> fail ("field " ^ k ^ " is not valid base64"))
    | `Null -> None
    | _ -> fail ("field " ^ k ^ " must be bytes")

  let bytes j k =
    match bytes_opt j k with Some b -> b | None -> fail ("missing field " ^ k)

  let list_field j k =
    match field j k with
    | `List xs -> xs
    | `Null -> []
    | _ -> fail ("field " ^ k ^ " must be an array")

  let parse_check_access j = (bool j "read", bool j "write")

  type space_view = {
    space : string;
    repo_rev : string option;
    data : string option;
    space_rev : string option;
  }

  let parse_list_spaces j =
    let spaces =
      List.map
        (fun v ->
          {
            space = str v "space";
            repo_rev = str_opt v "repoRev";
            data = bytes_opt v "data";
            space_rev = str_opt v "spaceRev";
          })
        (list_field j "spaces")
    in
    (spaces, str_opt j "cursor")

  type writer_update =
    | Repo_write of {
        repo : string;
        repo_rev : string;
        data : string;
        space_rev : string;
        prev_space_rev : string option;
      }
    | Repo_removed of {
        repo : string;
        space_rev : string;
        prev_space_rev : string option;
      }

  let defs = "com.atproto.space.defs"
  let repo_write_type = defs ^ "#repoWrite"
  let repo_removed_type = defs ^ "#repoRemoved"

  let parse_writer_update j =
    match str_opt j "$type" with
    | Some t when t = repo_write_type ->
        Repo_write
          {
            repo = str j "repo";
            repo_rev = str j "repoRev";
            data = bytes j "data";
            space_rev = str j "spaceRev";
            prev_space_rev = str_opt j "prevSpaceRev";
          }
    | Some t when t = repo_removed_type ->
        Repo_removed
          {
            repo = str j "repo";
            space_rev = str j "spaceRev";
            prev_space_rev = str_opt j "prevSpaceRev";
          }
    | t ->
        fail ("unknown writer update type: " ^ Option.value t ~default:"<none>")

  let is_known_writer_update j =
    match str_opt j "$type" with
    | Some t -> t = repo_write_type || t = repo_removed_type
    | None -> false

  let writer_repo = function
    | Repo_write { repo; _ } | Repo_removed { repo; _ } -> repo

  type space_update =
    | Writer of writer_update
    | Space_deleted
    | Registration_expired of string
    | Unknown_update of string

  type notification = {
    notify_space : string;
    notify_token : string;
    update : space_update;
  }

  let parse_notify_space_update j =
    let update = field j "update" in
    let u =
      match str_opt update "$type" with
      | Some t when t = notify_space_update_nsid ^ "#spaceDeleted" ->
          Space_deleted
      | Some t when t = notify_space_update_nsid ^ "#registrationExpired" ->
          Registration_expired (str update "spaceRev")
      | Some t when t = repo_write_type || t = repo_removed_type ->
          Writer (parse_writer_update update)
      | Some t -> Unknown_update t
      | None -> fail "update has no $type"
    in
    let notify_space = str j "space" in
    ensure_space notify_space;
    { notify_space; notify_token = str j "token"; update = u }

  let parse_confirm_registration j =
    let space = str j "space" in
    ensure_space space;
    (space, str j "token", str j "challenge")

  let confirm_registration_response ~challenge =
    `Assoc [ ("challenge", `String challenge) ]

  type write_result = {
    uri : string;
    cid : string;
    validation_status : string option;
  }

  let parse_write_result j =
    {
      uri = str j "uri";
      cid = str j "cid";
      validation_status = str_opt j "validationStatus";
    }

  type applied = Created of write_result | Updated of write_result | Deleted

  let parse_apply_writes j =
    List.map
      (fun r ->
        match str_opt r "$type" with
        | Some t when t = apply_writes_nsid ^ "#createResult" ->
            Created (parse_write_result r)
        | Some t when t = apply_writes_nsid ^ "#updateResult" ->
            Updated (parse_write_result r)
        | Some t when t = apply_writes_nsid ^ "#deleteResult" -> Deleted
        | t ->
            fail
              ("unknown applyWrites result: " ^ Option.value t ~default:"<none>"))
      (list_field j "results")

  type listed_record = {
    collection : string;
    rkey : string;
    cid : string;
    value : Yojson.Safe.t option;
  }

  let parse_list_records j =
    let records =
      List.map
        (fun r ->
          {
            collection = str r "collection";
            rkey = str r "rkey";
            cid = str r "cid";
            value = (match field r "value" with `Null -> None | v -> Some v);
          })
        (list_field j "records")
    in
    (records, str_opt j "cursor")

  (* ---- The user's PDS ---- *)

  let pds_get ?transport (pds : pds) nsid query =
    let url = xrpc_url pds.origin nsid query in
    request ?transport ~meth:"GET" ~url ~headers:(pds.auth ~meth:"GET" ~url) ()

  let pds_post ?transport ?content_type (pds : pds) nsid body =
    let url = xrpc_url pds.origin nsid [] in
    request ?transport ?content_type ~meth:"POST" ~url
      ~headers:(pds.auth ~meth:"POST" ~url)
      ~body ()

  let pds_post_json ?transport pds nsid json =
    json_of (pds_post ?transport pds nsid (Yojson.Safe.to_string json))

  let create_space ?transport pds ~space_type ?skey ~policy () =
    str
      (pds_post_json ?transport pds create_space_nsid
         (create_space_body ~space_type ?skey ~policy ()))
      "space"

  let get_space ?transport pds ~space =
    ensure_space space;
    match
      field
        (json_of (pds_get ?transport pds get_space_nsid [ ("space", space) ]))
        "policy"
    with
    | `Assoc _ as policy -> policy
    | _ -> fail "missing field policy"

  let update_space ?transport pds ~space ~policy =
    ignore
      (pds_post_json ?transport pds update_space_nsid
         (update_space_body ~space ~policy))

  let update_policy ?transport pds ~space ?expected_type f =
    let current = get_space ?transport pds ~space in
    let t =
      match policy_type current with
      | Some t -> t
      | None -> fail "the policy has no $type"
    in
    (match expected_type with
    | Some e when e <> t -> fail ("unsupported space policy: " ^ t)
    | _ -> ());
    let next =
      match f current with
      | `Assoc fs -> (
          match List.assoc_opt "$type" fs with
          | None -> `Assoc (("$type", `String t) :: fs)
          | Some (`String t') when t' = t -> `Assoc fs
          | Some _ ->
              fail "update_policy cannot change the $type (use update_space)")
      | _ -> fail "a policy must be an object"
    in
    update_space ?transport pds ~space ~policy:next;
    next

  let delete_space ?transport pds ~space =
    ignore (pds_post_json ?transport pds delete_space_nsid (space_body ~space))

  let list_spaces ?transport pds ?space_did ?space_type ?limit ?cursor () =
    parse_list_spaces
      (json_of
         (pds_get ?transport pds list_spaces_nsid
            (list_spaces_query ?space_did ?space_type ?limit ?cursor ())))

  let get_delegation_token ?transport pds ~space =
    ensure_space space;
    str
      (json_of
         (pds_get ?transport pds get_delegation_token_nsid [ ("space", space) ]))
      "token"

  let delegation_token_provider ?transport pds space =
    Some (get_delegation_token ?transport pds ~space)

  let client_attestation_provider ~sign ~client_id ?kid () ~aud =
    Some (Space_credential.sign_attestation ~sign ~client_id ~aud ?kid ())

  let create_record ?transport pds ~space ~repo ~collection ?rkey ?validate
      ~record () =
    parse_write_result
      (pds_post_json ?transport pds create_record_nsid
         (create_record_body ~space ~repo ~collection ?rkey ?validate ~record ()))

  let put_record ?transport pds ~space ~repo ~collection ~rkey ?validate ~record
      () =
    parse_write_result
      (pds_post_json ?transport pds put_record_nsid
         (put_record_body ~space ~repo ~collection ~rkey ?validate ~record ()))

  let delete_record ?transport pds ~space ~repo ~collection ~rkey =
    ignore
      (pds_post_json ?transport pds delete_record_nsid
         (delete_record_body ~space ~repo ~collection ~rkey))

  let apply_writes ?transport pds ~space ~repo ?validate writes =
    parse_apply_writes
      (pds_post_json ?transport pds apply_writes_nsid
         (apply_writes_body ~space ~repo ?validate writes))

  let clear_records ?transport pds ~space ~repo =
    ignore
      (pds_post_json ?transport pds clear_records_nsid
         (clear_records_body ~space ~repo))

  let get_own_record ?transport pds ~space ~repo ~collection ~rkey =
    json_of
      (pds_get ?transport pds get_record_nsid
         (record_query ~space ~repo ~collection ~rkey))

  let list_own_records ?transport pds ~space ~repo ?collection ?limit ?cursor
      ?exclude_values () =
    parse_list_records
      (json_of
         (pds_get ?transport pds list_records_nsid
            (list_records_query ~space ~repo ?collection ?limit ?cursor
               ?exclude_values ())))

  let remove_writer ?transport pds ~space ~repo =
    ignore
      (pds_post_json ?transport pds remove_writer_nsid
         (remove_writer_body ~space ~repo))

  let export_space_meta ?transport pds ~space =
    ensure_space space;
    let r =
      pds_get ?transport pds export_space_meta_nsid [ ("space", space) ]
    in
    Space_sync.read_space_meta r.body

  let import_space_meta ?transport pds star =
    ignore
      (pds_post ?transport ~content_type:star_media_type pds
         import_space_meta_nsid star)

  let import_repo ?transport pds star =
    ignore
      (pds_post ?transport ~content_type:star_media_type pds import_repo_nsid
         star)

  let list_members ?transport pds ~space ?limit ?cursor () =
    ensure_space space;
    let j =
      json_of
        (pds_get ?transport pds memberspace_list_members_nsid
           ([ ("space", space) ] @ opt_int "limit" limit @ opt_q "cursor" cursor))
    in
    let members = List.map member_of_json (list_field j "members") in
    (members, str_opt j "cursor")

  let put_members ?transport pds ~space members =
    ignore
      (pds_post_json ?transport pds memberspace_put_members_nsid
         (put_members_body ~space members))

  let remove_members ?transport pds ~space dids =
    ignore
      (pds_post_json ?transport pds memberspace_remove_members_nsid
         (remove_members_body ~space dids))

  let reserve_kem_key ?transport pds ?did () =
    Option.iter (ensure_did "did") did;
    str
      (pds_post_json ?transport pds reserve_kem_key_nsid
         (`Assoc (opt_str "did" did)))
      "kemKey"

  (* ---- Reader ---- *)

  type reader = {
    space_ref : string;
    space : At_uri.Space.space;
    transport : transport;
    resolver : resolver;
    own : pds option;  (** {!open_client}: the user's PDS. *)
    delegation_token : string -> string option;
    client_attestation : aud:string -> string option;
    notify : string -> notify option;
    mutable credential : Space_credential.held option;
  }

  let make_reader ~transport ?resolver ?own ~delegation_token
      ~client_attestation ~notify space_ref =
    let space =
      try At_uri.Space.ref_of_string space_ref
      with At_uri.Space.Invalid m -> fail m
    in
    let resolver =
      match resolver with Some r -> r | None -> default_resolver ()
    in
    {
      space_ref;
      space;
      transport;
      resolver;
      own;
      delegation_token;
      client_attestation;
      notify;
      credential = None;
    }

  let open_reader ?(transport = cohttp_transport) ?resolver
      ?(delegation_token = fun _ -> None)
      ?(client_attestation = fun ~aud:_ -> None) ?(notify = fun _ -> None)
      space_ref =
    make_reader ~transport ?resolver ~delegation_token ~client_attestation
      ~notify space_ref

  let open_client ?(transport = cohttp_transport) ?resolver
      ?(client_attestation = fun ~aud:_ -> None) ?(notify = fun _ -> None)
      (pds : pds) space_ref =
    if pds.did = None then fail "open_client needs the session's DID";
    make_reader ~transport ?resolver ~own:pds
      ~delegation_token:(delegation_token_provider ~transport pds)
      ~client_attestation ~notify space_ref

  let reader_space r = r.space_ref

  let authorize ?(renew = false) r =
    match r.credential with
    | Some held when (not renew) && not (Space_credential.needs_renewal held) ->
        held
    | _ -> (
        (* A renewal re-resolves the space host, in case it moved. *)
        let host = r.resolver.pds_of ~refresh:renew r.space.space_did in
        let key = Space_credential.generate_key () in
        let body =
          authorize_space_sync_body ~space:r.space_ref
            ~credential_key:(Space_credential.key_did key)
            ?delegation_token:(r.delegation_token r.space_ref)
            ?client_attestation:
              (r.client_attestation
                 ~aud:(Space_credential.space_host_aud r.space.space_did))
            ?notify:(r.notify r.space_ref) ()
        in
        match
          request ~transport:r.transport ~meth:"POST"
            ~url:(xrpc_url host authorize_space_sync_nsid [])
            ~headers:[]
            ~body:(Yojson.Safe.to_string body)
            ()
        with
        | exception (Xrpc_error (_, "SpaceDeleted", _) as e) ->
            (* Syncers are expected to drop a deleted space. *)
            r.credential <- None;
            raise e
        | resp ->
            let j = json_of resp in
            let held =
              try
                Space_credential.hold ?space_rev:(str_opt j "spaceRev") key
                  (str j "credential")
              with Space_credential.Invalid m -> fail m
            in
            r.credential <- Some held;
            held)

  (* GET [nsid] on [audience]'s PDS with the space credential; retry once
     on 401 with a renewed credential and the host resolved again. [extra]
     is evaluated per attempt. *)
  let credential_get r ~audience ?(extra = fun () -> []) nsid query =
    let attempt ~renew =
      (* Resolve first, to skip the credential if the host is unknown. *)
      let host = r.resolver.pds_of ~refresh:renew audience in
      let held = authorize ~renew r in
      let url = xrpc_url host nsid query in
      let headers =
        Space_credential.sign_headers ~credential:held.token ~audience held.key
        @ extra ()
      in
      r.transport ~meth:"GET" ~url ~headers ~body:None
    in
    let resp = attempt ~renew:false in
    let resp = if resp.status = 401 then attempt ~renew:true else resp in
    raise_for_status resp;
    resp

  let is_own r repo =
    match r.own with Some { did = Some d; _ } -> d = repo | _ -> false

  (* GET on a repo's host: the session for the user's own repo (as
     upstream [SpaceClient.repoXrpc]), the space credential otherwise. *)
  let repo_get r ~repo ?(extra = fun () -> []) nsid query =
    match r.own with
    | Some pds when is_own r repo ->
        let url = xrpc_url pds.origin nsid query in
        request ~transport:r.transport ~meth:"GET" ~url
          ~headers:(pds.auth ~meth:"GET" ~url @ extra ())
          ()
    | _ -> credential_get r ~audience:repo ~extra nsid query

  (* A DID document without a KEM key is resolved again: the key may have
     been added since it was cached. *)
  let kem_key r ~refresh repo =
    try r.resolver.kem_key_of ~refresh repo
    with Space_mac.Kem_error _ when not refresh ->
      r.resolver.kem_key_of ~refresh:true repo

  (* GET asking for a MAC, under a fresh encapsulation per attempt
     (retries included): a key share can only be used once. *)
  let mac_get r ~repo ~refresh profile nsid query =
    let kem_key = kem_key r ~refresh repo in
    let enc = ref None in
    let extra () =
      let e = Space_mac.encapsulate kem_key in
      enc := Some e;
      [
        ( "Accept-Signature",
          Space_mac.format_request profile ~key_share:e.key_share );
      ]
    in
    let resp = repo_get r ~repo ~extra nsid query in
    (resp, Option.get !enc)

  let verification_message = function
    | Space_mac.Mac_error m
    | Space_commit.Invalid m
    | Space_sync.Verification_error m ->
        Some m
    | _ -> None

  (* Retry a verification once with the author's KEM key re-resolved (it
     may have been rotated), then fail as upstream [#verified]. *)
  let verified what attempt =
    match attempt ~refresh:false with
    | v -> v
    | exception e when verification_message e <> None -> (
        match attempt ~refresh:true with
        | v -> v
        | exception e -> (
            match verification_message e with
            | Some m ->
                raise
                  (Space_sync.Verification_error
                     (what ^ " failed verification: " ^ m))
            | None -> raise e))

  let list_writers r ?limit ?cursor () =
    let j =
      json_of
        (credential_get r ~audience:r.space.space_did list_writers_nsid
           (list_writers_query ~space:r.space_ref ?limit ?cursor ()))
    in
    let repos =
      List.filter_map
        (fun e ->
          if is_known_writer_update e then Some (parse_writer_update e)
          else None)
        (list_field j "repos")
    in
    (repos, str_opt j "cursor")

  (* Every page from [cursor]; stops if the host repeats a cursor. *)
  let all_pages page cursor =
    let rec go cursor acc =
      let items, next = page cursor in
      let acc = List.rev_append items acc in
      match next with
      | Some c when Some c <> cursor -> go (Some c) acc
      | _ -> List.rev acc
    in
    go cursor []

  let writers r ?cursor () =
    all_pages (fun cursor -> list_writers r ?cursor ()) cursor

  let get_record r ~repo ~collection ~rkey =
    let query = record_query ~space:r.space_ref ~repo ~collection ~rkey in
    if is_own r repo then
      let j = json_of (repo_get r ~repo get_record_nsid query) in
      match field j "value" with
      | `Null -> fail "missing field value"
      | value -> (str j "cid", value)
    else
      let uri =
        At_uri.Space.record_uri r.space ~author_did:repo ~collection ~rkey
      in
      verified ("record " ^ uri) (fun ~refresh ->
          let resp, enc =
            mac_get r ~repo ~refresh Space_mac.Record get_record_nsid query
          in
          let j = json_of resp in
          let cid = str j "cid" in
          let value = field j "value" in
          Space_mac.verify_record ~uri enc resp.headers
            ~response_uri:(str j "uri") ~cid ~value;
          (cid, value))

  let list_records r ~repo ?collection ?limit ?cursor ?exclude_values () =
    parse_list_records
      (json_of
         (repo_get r ~repo list_records_nsid
            (list_records_query ~space:r.space_ref ~repo ?collection ?limit
               ?cursor ?exclude_values ())))

  let records r ~repo ?collection ?exclude_values () =
    all_pages
      (fun cursor ->
        list_records r ~repo ?collection ?cursor ?exclude_values ())
      None

  let verify_commit r ~repo enc headers j =
    let c = Space_commit.of_json (field j "commit") in
    Space_mac.verify_commit ~space:r.space_ref ~repo enc headers c;
    c

  let get_latest_commit r ~repo =
    ensure_did "repo" repo;
    verified ("commit of " ^ repo) (fun ~refresh ->
        let resp, enc =
          mac_get r ~repo ~refresh Space_mac.Commit get_latest_commit_nsid
            [ ("space", r.space_ref); ("repo", repo) ]
        in
        verify_commit r ~repo enc resp.headers (json_of resp))

  let get_repo r ~repo =
    ensure_did "repo" repo;
    verified ("repo " ^ repo) (fun ~refresh ->
        let resp, enc =
          mac_get r ~repo ~refresh Space_mac.Commit get_repo_nsid
            [ ("space", r.space_ref); ("repo", repo) ]
        in
        Space_sync.verify_repo ~space:r.space_ref ~repo enc resp.headers
          resp.body)

  let list_repo_ops r ~repo ?since ?limit ?cursor ?exclude_values () =
    let query =
      list_repo_ops_query ~space:r.space_ref ~repo ?since ?limit ?cursor
        ?exclude_values ()
    in
    verified ("operations of " ^ repo) (fun ~refresh ->
        let resp, enc =
          mac_get r ~repo ~refresh Space_mac.Commit list_repo_ops_nsid query
        in
        let j = json_of resp in
        let c = verify_commit r ~repo enc resp.headers j in
        let ops =
          try List.map Space_sync.parse_op_entry (list_field j "ops")
          with Space_sync.Verification_error m -> fail m
        in
        (ops, c, str_opt j "cursor"))

  let sync_repo r ~repo ~(head : Space_sync.head) ~lookup =
    let rec pages cursor acc =
      let ops, commit, next =
        list_repo_ops r ~repo ~since:head.rev ?cursor ()
      in
      let acc = List.rev_append ops acc in
      match next with
      | Some c when Some c = cursor ->
          raise
            (Space_sync.Repo_gap
               ("repo " ^ repo ^ " operation log repeated its cursor"))
      | Some c -> pages (Some c) acc
      | None -> (List.rev acc, commit)
    in
    let ops, commit = pages None [] in
    let result = Space_sync.apply_ops ~head ~lookup ~commit ops in
    let changes =
      List.map
        (fun (c : Space_sync.change) ->
          match (c.cid, c.record) with
          | Some cid, None ->
              let got, value =
                get_record r ~repo ~collection:c.collection ~rkey:c.rkey
              in
              let got =
                try Cid.of_string got
                with _ -> fail ("invalid record cid: " ^ got)
              in
              if not (Cid.equal got cid) then
                raise
                  (Space_sync.Repo_gap
                     ("repo " ^ repo ^ " changed while syncing"));
              { c with record = Some value }
          | _ -> c)
        result.changes
    in
    { result with changes }

  type snapshot = {
    commit : Space_commit.t;
    records : Space_sync.record list;
    head : Space_sync.head;
  }

  let repo_snapshot r ~repo =
    let commit, records = get_repo r ~repo in
    {
      commit;
      records;
      head = Space_sync.head_of_records ~rev:commit.rev records;
    }

  type pull = Changes of Space_sync.changes | Snapshot of snapshot | Empty

  let is_repo_not_found = function
    | Xrpc_error (_, "RepoNotFound", _) -> true
    | _ -> false

  let pull_repo r ~repo ?head ~lookup () =
    let incremental =
      match head with
      | None -> None
      | Some head -> (
          try Some (Changes (sync_repo r ~repo ~head ~lookup)) with
          | e when is_repo_not_found e -> Some Empty
          | Space_sync.Repo_gap _ | Space_sync.Verification_error _ -> None)
    in
    match incremental with
    | Some p -> p
    | None -> (
        match repo_snapshot r ~repo with
        | exception e when is_repo_not_found e -> Empty
        | s ->
            (match head with
            | Some h when String.compare s.commit.rev h.rev < 0 ->
                raise
                  (Space_sync.Repo_gap
                     ("repo " ^ repo ^ " is older than its known state"))
            | _ -> ());
            Snapshot s)

  (* Errors meaning that a writer's repo holds no readable data. *)
  let is_unavailable = function
    | Xrpc_error
        ( _,
          ( "RepoNotFound" | "RepoTakendown" | "RepoSuspended"
          | "RepoDeactivated" ),
          _ ) ->
        true
    | _ -> false

  let all_records r =
    (* A repo listed again was updated while listing: its last entry is
       current. *)
    let latest = Hashtbl.create 16 in
    let order =
      List.fold_left
        (fun order u ->
          let repo = writer_repo u in
          let order =
            if Hashtbl.mem latest repo then order else repo :: order
          in
          Hashtbl.replace latest repo u;
          order)
        [] (writers r ())
    in
    List.concat_map
      (fun repo ->
        match Hashtbl.find latest repo with
        | Repo_removed _ -> []
        | Repo_write _ -> (
            match repo_snapshot r ~repo with
            | exception e when is_unavailable e -> []
            | s -> List.map (fun record -> (repo, record)) s.records))
      (List.rev order)

  let get_blob r ~repo ~cid =
    ensure_did "repo" repo;
    let expected =
      match Cid.of_string cid with
      | c when Cid.is_blessed ~codec:Cid.Raw c -> c
      | _ | (exception _) -> fail (cid ^ " is not a raw CID")
    in
    let resp =
      repo_get r ~repo get_blob_nsid
        [ ("space", r.space_ref); ("repo", repo); ("cid", cid) ]
    in
    if not (Cid.equal (Cid.create ~codec:Cid.Raw resp.body) expected) then
      raise
        (Space_sync.Verification_error ("blob " ^ cid ^ " failed verification"));
    resp.body

  let list_blobs r ~repo ?limit ?cursor () =
    ensure_did "repo" repo;
    let j =
      json_of
        (repo_get r ~repo list_blobs_nsid
           ([ ("space", r.space_ref); ("repo", repo) ]
           @ opt_int "limit" limit @ opt_q "cursor" cursor))
    in
    let cids =
      List.map
        (function `String s -> s | _ -> fail "cids must be strings")
        (list_field j "cids")
    in
    (cids, str_opt j "cursor")
end
