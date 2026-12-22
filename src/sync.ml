open Session
open Cohttp_client
open App
open Car

(** [com.atproto.sync] — latest commit, repo CAR, blobs, and host status. *)
module Sync = struct
  type latest_commit = { cid : string; rev : string }

  type repo_list_item = {
    did : string;
    head : string;
    rev : string;
    active : bool option;
    status : string option;
  }

  type list_repos = { cursor : string option; repos : repo_list_item list }
  type list_blobs = { cursor : string option; cids : string list }

  let create_sync_endpoint (query_name : string) : string =
    "com.atproto.sync." ^ query_name

  let host_of ?host (s : Session.session option) =
    match host with
    | Some h -> h
    | None -> (
        match s with
        | Some sess -> sess.atp_host
        | None -> Session.atp_host_from_env)

  let headers_of (s : Session.session option) =
    let application_json = Cohttp_client.application_json_setting_tuple in
    match s with
    | Some sess ->
        Cohttp_client.create_headers_from_pairs
          [ application_json; Session.bearer_token_from_session sess ]
    | None -> Cohttp_client.create_headers_from_pairs [ application_json ]

  (* JSON GET/POST go through Client. Always pass ~host so unauthenticated
     calls stay on ATP_HOST / the session PDS, not Client's AppView default. *)
  let request_json ?host ?session endpoint pairs =
    let host = host_of ?host session in
    Client.Client.get_json ?session ~host endpoint pairs

  let request_bytes ?host ?session endpoint pairs =
    let host = host_of ?host session in
    let base_url = App.create_public_base_url ~host () in
    let url = App.create_endpoint_url base_url endpoint in
    let body = Cohttp_client.create_body_from_pairs pairs in
    let headers = headers_of session in
    let url = if body = "" then url else url ^ "?" ^ body in
    Lwt_main.run (Cohttp_client.get_ok url headers)

  let string_opt json field =
    match Yojson.Safe.Util.member field json with
    | `String s -> Some s
    | _ -> None

  let parse_latest_commit json : latest_commit =
    let open Yojson.Safe.Util in
    {
      cid = json |> member "cid" |> to_string;
      rev = json |> member "rev" |> to_string;
    }

  let parse_repo_list_item json : repo_list_item =
    let open Yojson.Safe.Util in
    {
      did = json |> member "did" |> to_string;
      head =
        (match json |> member "head" with
        | `String s -> s
        | _ -> ( match json |> member "cid" with `String s -> s | _ -> ""));
      rev = (match json |> member "rev" with `String s -> s | _ -> "");
      active =
        (match json |> member "active" with `Bool b -> Some b | _ -> None);
      status = string_opt json "status";
    }

  let parse_list_repos json : list_repos =
    let open Yojson.Safe.Util in
    {
      cursor = string_opt json "cursor";
      repos =
        (match json |> member "repos" with
        | `List items -> List.map parse_repo_list_item items
        | _ -> []);
    }

  let parse_list_blobs json : list_blobs =
    let open Yojson.Safe.Util in
    {
      cursor = string_opt json "cursor";
      cids =
        (match json |> member "cids" with
        | `List items ->
            List.filter_map (function `String s -> Some s | _ -> None) items
        | _ -> []);
    }

  let optional_pairs pairs =
    List.filter_map (fun (k, v) -> Option.map (fun x -> (k, x)) v) pairs

  (** Query-string pairs for [com.atproto.sync.getLatestCommit]. *)
  let get_latest_commit_body ~did : (string * string) list = [ ("did", did) ]

  (** Query-string pairs for [com.atproto.sync.getRepoStatus]. *)
  let get_repo_status_body ~did : (string * string) list = [ ("did", did) ]

  (** Query-string pairs for [com.atproto.sync.listRepos]. Optional
      [cursor] / [limit] map to the lexicon query. *)
  let list_repos_body ?cursor ?limit () : (string * string) list =
    Client.Client.opt_pair "cursor" cursor @ Client.Client.opt_int "limit" limit

  (** Query-string pairs for [com.atproto.sync.listBlobs]. Optional
      [since] / [cursor] / [limit] map to the lexicon query. *)
  let list_blobs_body ~did ?since ?cursor ?limit () : (string * string) list =
    (("did", did) :: Client.Client.opt_pair "since" since)
    @ Client.Client.opt_pair "cursor" cursor
    @ Client.Client.opt_int "limit" limit

  (** Query-string pairs for [com.atproto.sync.listHosts]. Optional
      [cursor] / [limit] map to the lexicon query. *)
  let list_hosts_body ?cursor ?limit () : (string * string) list =
    Client.Client.opt_pair "cursor" cursor @ Client.Client.opt_int "limit" limit

  (** Query-string pairs for [com.atproto.sync.getHostStatus]. *)
  let get_host_status_body ~hostname : (string * string) list =
    [ ("hostname", hostname) ]

  (** Query-string pairs for [com.atproto.sync.listReposByCollection].
      Optional [cursor] / [limit] map to the lexicon query. *)
  let list_repos_by_collection_body ~collection ?cursor ?limit () :
      (string * string) list =
    (("collection", collection) :: Client.Client.opt_pair "cursor" cursor)
    @ Client.Client.opt_int "limit" limit

  (** Latest commit CID and rev for [did] via
      [com.atproto.sync.getLatestCommit]. Optional [host] / [session] select
      the PDS; otherwise [ATP_HOST] or [bsky.social]. Shares
      [get_latest_commit_body] with callers that need the query pairs. *)
  let get_latest_commit ?host ?session (did : string) : latest_commit =
    request_json ?host ?session
      (create_sync_endpoint "getLatestCommit")
      (get_latest_commit_body ~did)
    |> parse_latest_commit

  (** Full repo CAR bytes for [did] via [com.atproto.sync.getRepo]. Optional
      [since] is a rev to diff from. *)
  let get_repo ?host ?session ?since (did : string) : string =
    request_bytes ?host ?session
      (create_sync_endpoint "getRepo")
      (("did", did) :: optional_pairs [ ("since", since) ])

  (** Parsed repo CAR for [did] via [com.atproto.sync.getRepo]. Optional
      [since] is a rev to diff from. *)
  let get_repo_car ?host ?session ?since (did : string) : Car.t =
    Car.parse (get_repo ?host ?session ?since did)

  (** Blob bytes for [did] / [cid] via [com.atproto.sync.getBlob]. *)
  let get_blob (s : Session.session) (did : string) (cid : string) :
      string Lwt.t =
    let host = s.atp_host in
    let base_url = App.create_public_base_url ~host () in
    let url =
      App.create_endpoint_url base_url (create_sync_endpoint "getBlob")
    in
    let body =
      Cohttp_client.create_body_from_pairs [ ("did", did); ("cid", cid) ]
    in
    let headers = headers_of (Some s) in
    Cohttp_client.get_ok (url ^ "?" ^ body) headers

  let image_types =
    [
      "image/jpeg";
      "image/png";
      "image/gif";
      "image/bmp";
      "image/webp";
      "image/svg+xml";
      "image/tiff";
    ]

  (** Write the [com.atproto.sync.getBlob] image for [did] / [cid] to
      [filename]. Writes nothing when the Content-Type is not an image.
      Raises [Error.Error.Xrpc_error] on HTTP status 400 or above. *)
  let download_image (s : Session.session) (did : string) (cid : string)
      (filename : string) : unit Lwt.t =
    let open Lwt.Infix in
    let url =
      App.create_endpoint_url (App.create_base_url s)
        (create_sync_endpoint "getBlob")
    in
    let query =
      Cohttp_client.create_body_from_pairs [ ("did", did); ("cid", cid) ]
    in
    Cohttp_client.request_full `GET
      (url ^ "?" ^ query)
      [ Session.bearer_token_from_session s ]
    >>= fun (status, headers, blob) ->
    Error.Error.check_response ~status blob;
    let content_type =
      List.find_map
        (fun (name, value) ->
          if String.lowercase_ascii name = "content-type" then
            Some (String.trim (List.hd (String.split_on_char ';' value)))
          else None)
        headers
    in
    match content_type with
    | Some ct when List.mem ct image_types ->
        Lwt_io.with_file ~mode:Lwt_io.Output filename (fun oc ->
            Lwt_io.write oc blob)
    | _ -> Lwt.return_unit

  let get_blocks_url ?host ?session ~did ~cids () : string =
    let host = host_of ?host session in
    let base_url = App.create_public_base_url ~host () in
    let url =
      App.create_endpoint_url base_url (create_sync_endpoint "getBlocks")
    in
    let body =
      Cohttp_client.create_body_from_pairs [ ("did", did) ]
      ^
      if cids = [] then "" else "&" ^ Cohttp_client.add_query_params "cids" cids
    in
    if body = "" then url else url ^ "?" ^ body

  (** Raw [com.atproto.sync.getBlocks] CAR bytes for [did] / [cids]. *)
  let get_blocks_bytes ?host ?session ~did ~cids () : string =
    let url = get_blocks_url ?host ?session ~did ~cids () in
    let headers = headers_of session in
    Lwt_main.run (Cohttp_client.get_ok url headers)

  (** Parsed CAR from [com.atproto.sync.getBlocks] for [did] / [cids]. *)
  let get_blocks_car ?host ?session ~did ~cids () : Car.t =
    Car.parse (get_blocks_bytes ?host ?session ~did ~cids ())

  (** [com.atproto.sync.getBlocks] CAR bytes for [did] / [cids] (Lwt
      wrapper around {!get_blocks_bytes}). *)
  let get_blocks (s : Session.session) (did : string) (cids : string list) :
      string Lwt.t =
    Lwt.return (get_blocks_bytes ~session:s ~did ~cids ())

  (** Record proof CAR bytes for [did] / [collection] / [rkey] via
      [com.atproto.sync.getRecord]. Optional [commit] pins the rev. *)
  let get_record ?host ?session ?commit (did : string) (collection : string)
      (rkey : string) : string =
    request_bytes ?host ?session
      (create_sync_endpoint "getRecord")
      (("did", did) :: ("collection", collection) :: ("rkey", rkey)
      :: optional_pairs [ ("commit", commit) ])

  (** Parsed record proof CAR via [com.atproto.sync.getRecord]. *)
  let get_record_car ?host ?session ?commit (did : string) (collection : string)
      (rkey : string) : Car.t =
    Car.parse (get_record ?host ?session ?commit did collection rkey)

  let record_path ~collection ~rkey = collection ^ "/" ^ rkey

  (** Blob CIDs for [did] via [com.atproto.sync.listBlobs]. Optional
      [since] / [cursor] / [limit] map to the lexicon query. Shares
      [list_blobs_body] with callers that need the query pairs. *)
  let list_blobs ?host ?session ?since ?cursor ?limit (did : string) :
      list_blobs =
    request_json ?host ?session
      (create_sync_endpoint "listBlobs")
      (list_blobs_body ~did ?since ?cursor ?limit ())
    |> parse_list_blobs

  (** Repos on the host via [com.atproto.sync.listRepos]. Optional
      [cursor] / [limit] map to the lexicon query. Shares
      [list_repos_body] with callers that need the query pairs. *)
  let list_repos ?host ?session ?cursor ?limit () : list_repos =
    request_json ?host ?session
      (create_sync_endpoint "listRepos")
      (list_repos_body ?cursor ?limit ())
    |> parse_list_repos

  type repo_status = {
    did : string;
    active : bool;
    status : string option;
    rev : string option;
  }

  type host = {
    hostname : string;
    seq : int64 option;
    account_count : int option;
    status : string option;
  }

  type list_hosts = { cursor : string option; hosts : host list }

  type host_status = {
    hostname : string;
    status : string option;
    seq : int64 option;
    account_count : int option;
  }

  type collection_repo = { did : string }

  type list_repos_by_collection = {
    cursor : string option;
    repos : collection_repo list;
  }

  let parse_repo_status json : repo_status =
    let open Yojson.Safe.Util in
    {
      did = json |> member "did" |> to_string;
      active = (match json |> member "active" with `Bool b -> b | _ -> false);
      status = string_opt json "status";
      rev = string_opt json "rev";
    }

  let parse_host json : host =
    let open Yojson.Safe.Util in
    {
      hostname =
        (match json |> member "hostname" with `String s -> s | _ -> "");
      seq =
        (match json |> member "seq" with
        | `Int n -> Some (Int64.of_int n)
        | `Intlit s -> Some (Int64.of_string s)
        | _ -> None);
      account_count =
        (match json |> member "accountCount" with
        | `Int n -> Some n
        | _ -> None);
      status = string_opt json "status";
    }

  let parse_list_hosts json : list_hosts =
    let open Yojson.Safe.Util in
    {
      cursor = string_opt json "cursor";
      hosts =
        (match json |> member "hosts" with
        | `List items -> List.map parse_host items
        | _ -> []);
    }

  let parse_host_status json : host_status =
    let h = parse_host json in
    {
      hostname = h.hostname;
      status = h.status;
      seq = h.seq;
      account_count = h.account_count;
    }

  let parse_list_repos_by_collection json : list_repos_by_collection =
    let open Yojson.Safe.Util in
    {
      cursor = string_opt json "cursor";
      repos =
        (match json |> member "repos" with
        | `List items ->
            List.filter_map
              (fun item ->
                match item |> member "did" with
                | `String did -> Some { did }
                | _ -> None)
              items
        | _ -> []);
    }

  (** Active / status / rev for [did] via
      [com.atproto.sync.getRepoStatus]. Shares [get_repo_status_body]
      with callers that need the query pairs. *)
  let get_repo_status ?host ?session (did : string) : repo_status =
    request_json ?host ?session
      (create_sync_endpoint "getRepoStatus")
      (get_repo_status_body ~did)
    |> parse_repo_status

  (** Upstream hosts via [com.atproto.sync.listHosts]. Optional
      [cursor] / [limit] map to the lexicon query. Shares
      [list_hosts_body] with callers that need the query pairs. *)
  let list_hosts ?host ?session ?cursor ?limit () : list_hosts =
    request_json ?host ?session
      (create_sync_endpoint "listHosts")
      (list_hosts_body ?cursor ?limit ())
    |> parse_list_hosts

  (** Status / seq / account count for [hostname] via
      [com.atproto.sync.getHostStatus]. Shares [get_host_status_body]
      with callers that need the query pairs. *)
  let get_host_status ?host ?session (hostname : string) : host_status =
    request_json ?host ?session
      (create_sync_endpoint "getHostStatus")
      (get_host_status_body ~hostname)
    |> parse_host_status

  (** Repos that have [collection] via
      [com.atproto.sync.listReposByCollection]. Optional [cursor] /
      [limit] map to the lexicon query. Shares
      [list_repos_by_collection_body] with callers that need the query
      pairs. *)
  let list_repos_by_collection ?host ?session ?cursor ?limit
      (collection : string) : list_repos_by_collection =
    request_json ?host ?session
      (create_sync_endpoint "listReposByCollection")
      (list_repos_by_collection_body ~collection ?cursor ?limit ())
    |> parse_list_repos_by_collection

  (** JSON body for [com.atproto.sync.requestCrawl]. *)
  let request_crawl_body (hostname : string) : Yojson.Safe.t =
    `Assoc [ ("hostname", `String hostname) ]

  (** Ask the host to crawl [hostname] via
      [com.atproto.sync.requestCrawl]. Empty procedure output stays
      [""] for existing callers. *)
  let request_crawl ?host ?session (hostname : string) : string =
    let host = host_of ?host session in
    let json =
      Client.Client.post_json ?session ~host
        (create_sync_endpoint "requestCrawl")
        (Yojson.Safe.to_string (request_crawl_body hostname))
    in
    match json with `Assoc [] -> "" | j -> Yojson.Safe.to_string j

  (* Deprecated 2023 endpoints kept as thin wrappers so older call sites compile. *)
  let get_head (s : Session.session) (did : string) : string =
    let c = get_latest_commit ~session:s did in
    Yojson.Safe.to_string
      (`Assoc [ ("cid", `String c.cid); ("rev", `String c.rev) ])

  let get_checkout (s : Session.session) (did : string) (_commit : string) :
      string =
    get_repo ~session:s did

  let get_commit_path (_s : Session.session) (_did : string) (_latest : string)
      (_earliest : string) : string =
    failwith
      "com.atproto.sync.getCommitPath was removed; use Sync.get_repo ?since"

  let get_repo_legacy (s : Session.session) (did : string) (_earliest : string)
      (_latest : string) : string =
    get_repo ~session:s did

  let list_blobs_legacy (s : Session.session) (did : string)
      (_earliest : string) (_latest : string) : string =
    let blobs = list_blobs ~session:s did in
    Yojson.Safe.to_string
      (`Assoc [ ("cids", `List (List.map (fun c -> `String c) blobs.cids)) ])

  let list_repos_legacy (s : Session.session) (limit : int) : string =
    let repos = list_repos ~session:s ~limit () in
    Yojson.Safe.to_string
      (`Assoc
        [
          ( "repos",
            `List
              (List.map
                 (fun (r : repo_list_item) ->
                   `Assoc
                     [
                       ("did", `String r.did);
                       ("head", `String r.head);
                       ("rev", `String r.rev);
                     ])
                 repos.repos) );
        ])

  let notify_of_update (_s : Session.session) (_hostname : string) : string =
    failwith "com.atproto.sync.notifyOfUpdate is deprecated; use request_crawl"
end
