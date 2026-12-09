(** AT Protocol OAuth authorization scopes (granular permissions).

    Grammar: [resource[:positional][?key=value&key=value]]
    https://github.com/bluesky-social/proposals/blob/main/0011-auth-scopes/README.md
    August 2025 implementation notes:
    https://github.com/bluesky-social/atproto/discussions/4118

    The [atproto] scope remains mandatory on every session. Transitional
    scopes ([transition:generic], [transition:chat.bsky], [transition:email])
    are still accepted. *)
module Oauth_scope = struct
  exception Invalid of string

  let fail msg = raise (Invalid msg)

  type resource_kind =
    | Atproto
    | Transition
    | Repo
    | Rpc
    | Blob
    | Identity
    | Account
    | Include
    | Other of string

  type t = {
    resource : resource_kind;
    positional : string option;
    params : (string * string) list;
  }

  (** Canonical resource-name string for a [resource_kind] ([atproto],
      [repo], …). *)
  let resource_name = function
    | Atproto -> "atproto"
    | Transition -> "transition"
    | Repo -> "repo"
    | Rpc -> "rpc"
    | Blob -> "blob"
    | Identity -> "identity"
    | Account -> "account"
    | Include -> "include"
    | Other s -> s

  (** Parse a resource-name string into [resource_kind] ([Other] if unknown). *)
  let resource_of_string = function
    | "atproto" -> Atproto
    | "transition" -> Transition
    | "repo" -> Repo
    | "rpc" -> Rpc
    | "blob" -> Blob
    | "identity" -> Identity
    | "account" -> Account
    | "include" -> Include
    | other -> Other other

  let split_once s sep =
    match String.index_opt s sep with
    | None -> (s, None)
    | Some i ->
        (String.sub s 0 i, Some (String.sub s (i + 1) (String.length s - i - 1)))

  let pct_decode s = try Uri.pct_decode s with _ -> s
  let pct_encode s = Uri.pct_encode ~component:`Query_value s

  let parse_params qs =
    if qs = "" then []
    else
      String.split_on_char '&' qs
      |> List.filter (fun p -> p <> "")
      |> List.map (fun p ->
             let k, v = split_once p '=' in
             (pct_decode k, match v with Some x -> pct_decode x | None -> ""))

  let params_get key params =
    List.filter_map (fun (k, v) -> if k = key then Some v else None) params

  let param_one key params =
    match params_get key params with [] -> None | hd :: _ -> Some hd

  (** Collection NSIDs on a [repo] scope: positional plus [collection] params. *)
  let collections_of (s : t) : string list =
    match s.positional with
    | Some p when p <> "" -> p :: params_get "collection" s.params
    | _ -> params_get "collection" s.params

  (** [action] values on a [repo] scope. Defaults to create/update/delete. *)
  let actions_of (s : t) : string list =
    let acts = params_get "action" s.params in
    if acts = [] then [ "create"; "update"; "delete" ] else acts

  (** Lexicon method NSIDs ([lxm]) on an [rpc] scope. *)
  let lxm_of (s : t) : string list =
    match s.positional with
    | Some p when p <> "" -> p :: params_get "lxm" s.params
    | _ -> params_get "lxm" s.params

  (** Audience DIDs ([aud]) on an [rpc] or [include] scope. *)
  let aud_of (s : t) : string list = params_get "aud" s.params

  let is_wildcard = function "*" -> true | _ -> false

  let starts_with ~prefix s =
    String.length s >= String.length prefix
    && String.sub s 0 (String.length prefix) = prefix

  (* RFC 3986 fragment: pchar / "/" / "?", with %XX escapes. *)
  let is_uri_fragment f =
    let n = String.length f in
    let hex c =
      match c with '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true | _ -> false
    in
    let rec go i =
      if i >= n then true
      else
        match f.[i] with
        | 'a' .. 'z'
        | 'A' .. 'Z'
        | '0' .. '9'
        | '-' | '.' | '_' | '~' | '!' | '$' | '&' | '\'' | '(' | ')' | '*' | '+'
        | ',' | ';' | '=' | ':' | '@' | '/' | '?' ->
            go (i + 1)
        | '%' -> i + 2 < n && hex f.[i + 1] && hex f.[i + 2] && go (i + 3)
        | _ -> false
    in
    go 0

  (** A [did:plc] or [did:web] (no path; a port only on [localhost]) with
      a non-empty [#fragment], as upstream [isAtprotoDidRefAbsolute]: the
      audience of an [rpc] or [include] scope. *)
  let is_atproto_did_ref (s : string) : bool =
    match String.index_opt s '#' with
    | None -> false
    | Some i ->
        let did = String.sub s 0 i in
        let frag = String.sub s (i + 1) (String.length s - i - 1) in
        frag <> ""
        && (not (String.contains frag '#'))
        && is_uri_fragment frag
        && Syntax.Syntax.is_valid_did did
        && (starts_with ~prefix:"did:plc:" did
           ||
           let host = String.sub did 8 (String.length did - 8) in
           starts_with ~prefix:"did:web:" did
           && (not (String.contains host ':'))
           &&
           match String.index_opt (String.lowercase_ascii host) '%' with
           | None -> true
           | Some _ ->
               starts_with ~prefix:"localhost%3a" (String.lowercase_ascii host)
           )

  type scope = t

  (** [space:] permissions ({e experimental}), as merged with permissioned
      data in
      {{:https://github.com/bluesky-social/atproto/pull/6031}bluesky-social/atproto#6031}
      ([@atproto/oauth-scopes] [SpacePermission]).

      {v
      space:<spaceType|*>?authority=<did|self|*>&skey=<rkey|*>
        &collection=<nsid|*>...&action=<read_self|read|create|update|delete>...
        &manage=<create|update|delete>...
      v}

      Defaults: [authority=self], [skey=*], no [collection] (no write
      targets), [action=read,create,update,delete], no [manage]. [read]
      implies [read_self]; reads ignore [collection]. A [self] authority
      is resolved to the user's DID when the token is issued
      ({!Space.resolve_authority}); unresolved, it matches nothing.

      These tokens still parse with the generic {!parse} (resource
      [Other "space"]); this module gives them a typed form, canonical
      serialization, and the upstream matching rules. *)
  module Space = struct
    let actions = [ "read_self"; "read"; "create"; "update"; "delete" ]

    (** [read_self] is omitted because [read] implies it. *)
    let default_actions = [ "read"; "create"; "update"; "delete" ]

    let manage_ops = [ "create"; "update"; "delete" ]

    type t = {
      space_type : string;  (** NSID or [*]. *)
      authority : string;  (** DID, [self], or [*]. *)
      skey : string;  (** Record key or [*]. *)
      collection : string list option;
          (** [None]: no write targets. [Some ["*"]]: every collection. *)
      action : string list;  (** Non-empty, canonical order. *)
      manage : string list option;  (** Canonical order. *)
    }

    type target = {
      target_type : string;
      target_authority : string;
      target_skey : string;
    }
    (** The space a check is about. Fields may be [*] for checks that
        span spaces (e.g. listing them); a wildcard target is matched
        only by a wildcard grant. *)

    type operation =
      | Read
      | Read_self
      | Write of string * string
          (** [(create|update|delete, collection)]. A collection of [*]
              is matched only by a grant for every collection. *)
      | Manage of string  (** [create|update|delete] the space itself. *)

    let is_space_type v = v = "*" || Syntax.Syntax.is_valid_nsid v
    let is_authority v = v = "*" || v = "self" || Syntax.Syntax.is_valid_did v
    let is_skey v = v = "*" || Syntax.Syntax.is_valid_record_key v
    let is_collection v = v = "*" || Syntax.Syntax.is_valid_nsid v
    let canonical known values = List.filter (fun k -> List.mem k values) known

    let normalize_collections = function
      | ([] | [ _ ]) as cs -> cs
      | cs when List.mem "*" cs -> [ "*" ]
      | cs -> List.sort_uniq String.compare cs

    let same_set a b =
      List.for_all (fun x -> List.mem x b) a
      && List.for_all (fun x -> List.mem x a) b

    let names =
      [ "spaceType"; "authority"; "skey"; "collection"; "action"; "manage" ]

    (** Typed form of a parsed generic token. Raises [Invalid] unless it
        is a well-formed [space:] permission. *)
    let of_scope (s : scope) : t =
      if s.resource <> Other "space" then fail "not a space scope";
      List.iter
        (fun (k, _) ->
          if not (List.mem k names) then
            fail ("unknown space scope parameter " ^ k))
        s.params;
      let single key ~validate ~default =
        match params_get key s.params with
        | [] -> default
        | [ v ] ->
            if validate v then v
            else fail (Printf.sprintf "invalid space scope %s: %s" key v)
        | _ -> fail ("space scope " ^ key ^ " must appear once")
      in
      let multi key ~validate =
        match params_get key s.params with
        | [] -> None
        | vs ->
            List.iter
              (fun v ->
                if not (validate v) then
                  fail (Printf.sprintf "invalid space scope %s: %s" key v))
              vs;
            Some vs
      in
      let space_type =
        match (s.positional, params_get "spaceType" s.params) with
        | Some _, _ :: _ -> fail "space scope type given twice"
        | Some p, [] ->
            if is_space_type p then p else fail ("invalid space type: " ^ p)
        | None, [ v ] ->
            if is_space_type v then v else fail ("invalid space type: " ^ v)
        | None, [] -> fail "space scope requires a space type"
        | None, _ -> fail "space scope spaceType must appear once"
      in
      {
        space_type;
        authority = single "authority" ~validate:is_authority ~default:"self";
        skey = single "skey" ~validate:is_skey ~default:"*";
        collection =
          Option.map normalize_collections
            (multi "collection" ~validate:is_collection);
        action =
          (match multi "action" ~validate:(fun a -> List.mem a actions) with
          | Some acts -> canonical actions acts
          | None -> default_actions);
        manage =
          Option.map (canonical manage_ops)
            (multi "manage" ~validate:(fun m -> List.mem m manage_ops));
      }

    (** Canonical token, as upstream formats it: defaults omitted,
        [action] / [manage] in canonical order, collections sorted. *)
    let to_scope (p : t) : scope =
      let opt key v default = if v = default then [] else [ (key, v) ] in
      let params =
        opt "authority" p.authority "self"
        @ opt "skey" p.skey "*"
        @ (match p.collection with
          | Some cs ->
              List.map (fun c -> ("collection", c)) (normalize_collections cs)
          | None -> [])
        @ (let acts = canonical actions p.action in
           if same_set acts default_actions then []
           else List.map (fun a -> ("action", a)) acts)
        @
        match p.manage with
        | Some ms -> List.map (fun m -> ("manage", m)) (canonical manage_ops ms)
        | None -> []
      in
      { resource = Other "space"; positional = Some p.space_type; params }

    (* Upstream leaves [: / + , @ %] unescaped in scope strings. *)
    let encode s =
      let b = Buffer.create (String.length s) in
      String.iter
        (fun c ->
          match c with
          | 'A' .. 'Z'
          | 'a' .. 'z'
          | '0' .. '9'
          | '-' | '.' | '_' | '*' | ':' | '/' | '+' | ',' | '@' | '%' ->
              Buffer.add_char b c
          | c -> Buffer.add_string b (Printf.sprintf "%%%02X" (Char.code c)))
        s;
      Buffer.contents b

    let to_string (p : t) : string =
      let s = to_scope p in
      let head = "space:" ^ encode p.space_type in
      match s.params with
      | [] -> head
      | ps ->
          head ^ "?"
          ^ String.concat "&" (List.map (fun (k, v) -> k ^ "=" ^ encode v) ps)

    (** Raises [Invalid] unless [raw] is a well-formed [space:] token. *)
    let of_string (raw : string) : t =
      let token = String.trim raw in
      let head, query = split_once token '?' in
      let resource, positional = split_once head ':' in
      if resource <> "space" then fail ("not a space scope: " ^ raw);
      of_scope
        {
          resource = Other "space";
          positional = Option.map pct_decode positional;
          params = (match query with Some q -> parse_params q | None -> []);
        }

    let of_string_opt raw = try Some (of_string raw) with Invalid _ -> None

    (** Whether [nsid] is under the authority of the permission set
        [include_nsid] (its group, up to the last dot), as upstream
        [IncludeScope.isParentAuthorityOf]; [*] never is. *)
    let is_parent_authority ~include_nsid nsid =
      nsid <> "*"
      &&
      match String.rindex_opt include_nsid '.' with
      | None -> false
      | Some dot ->
          String.length nsid > dot + 1
          && String.sub nsid 0 (dot + 1) = String.sub include_nsid 0 (dot + 1)

    (** A [space] permission of the permission set [include_nsid], or
        [None] if it is malformed or its space type is outside the set's
        authority (collections may be under any authority). Fields keep
        their lexicon shape: [spaceType], [authority], and [skey] are
        strings; [collection], [action], and [manage] are arrays. *)
    let of_permission ~include_nsid (p : Lexicon.Lexicon.permission) : t option
        =
      if p.resource <> "space" then None
      else
        let param (k, v) =
          match (k, v) with
          | ("type" | "resource"), _ -> []
          | ("spaceType" | "authority" | "skey"), `String s -> [ (k, s) ]
          | ("collection" | "action" | "manage"), `List xs ->
              List.map
                (function
                  | `String s -> (k, s)
                  | _ -> fail ("space permission " ^ k ^ " must be strings"))
                xs
          | _ -> fail ("invalid space permission field " ^ k)
        in
        match
          of_scope
            {
              resource = Other "space";
              positional = None;
              params = List.concat_map param p.fields;
            }
        with
        | t when is_parent_authority ~include_nsid t.space_type -> Some t
        | _ -> None
        | exception Invalid _ -> None

    (** The [space] permissions of a permission set ([set.id] is the
        [include:] NSID; none without it). *)
    let of_permission_set (set : Lexicon.Lexicon.permission_set) : t list =
      match set.id with
      | None -> []
      | Some include_nsid ->
          List.filter_map (of_permission ~include_nsid) set.permissions

    (** The [space:] permissions in a space-separated scope string,
        including those an [include:] token carries when
        [get_permission_set] provides its set (as upstream
        [listSpacePermissions]); other tokens are skipped. *)
    let of_scopes ?(get_permission_set = fun _ -> None) (scope : string) :
        t list =
      String.split_on_char ' ' scope
      |> List.concat_map (fun token ->
             let head, query = split_once (String.trim token) '?' in
             match split_once head ':' with
             | "include", positional -> (
                 let nsid =
                   match positional with
                   | Some n -> Some (pct_decode n)
                   | None ->
                       param_one "nsid"
                         (match query with
                         | Some q -> parse_params q
                         | None -> [])
                 in
                 match Option.bind nsid get_permission_set with
                 | Some (set : Lexicon.Lexicon.permission_set) ->
                     of_permission_set { set with id = nsid }
                 | None -> [])
             | _ -> Option.to_list (of_string_opt token))

    let target ~space_type ~authority ~skey =
      {
        target_type = space_type;
        target_authority = authority;
        target_skey = skey;
      }

    (** Target for a space ref ([at:space/{did}/{type}/{skey}]); the
        space DID is the authority. *)
    let target_of_ref (space_ref : string) : target =
      match At_uri.Space.ref_of_string space_ref with
      | r -> target ~space_type:r.space_type ~authority:r.space_did ~skey:r.skey
      | exception At_uri.Space.Invalid m -> fail m

    let matches (p : t) (tg : target) (op : operation) : bool =
      (p.space_type = "*" || p.space_type = tg.target_type)
      && (p.authority = "*" || p.authority = tg.target_authority)
      && (p.skey = "*" || p.skey = tg.target_skey)
      &&
      match op with
      | Manage m -> (
          match p.manage with Some ms -> List.mem m ms | None -> false)
      | Read -> List.mem "read" p.action
      | Read_self -> List.mem "read" p.action || List.mem "read_self" p.action
      | Write (a, collection) -> (
          List.mem a p.action
          &&
          match p.collection with
          | Some cs -> List.mem "*" cs || List.mem collection cs
          | None -> false)

    (** True when any [space:] token in [scope] allows [op] on [tg]. *)
    let allows (scope : string) (tg : target) (op : operation) : bool =
      List.exists (fun p -> matches p tg op) (of_scopes scope)

    (** The narrowest token that allows [op] on [tg] (upstream
        [scopeNeededFor]); for a missing-scope error or an
        authorization request. *)
    let scope_needed_for (tg : target) (op : operation) : string =
      let action, collection, manage =
        match op with
        | Read -> ([ "read" ], None, None)
        | Read_self -> ([ "read_self" ], None, None)
        | Write (a, c) -> ([ a ], Some [ c ], None)
        | Manage m -> ([ "read_self" ], None, Some [ m ])
      in
      to_string
        {
          space_type = tg.target_type;
          authority = tg.target_authority;
          skey = tg.target_skey;
          collection;
          action;
          manage;
        }

    (** Replace a [self] authority with the granting user's DID (at
        token issuance). *)
    let resolve_authority (p : t) ~(did : string) : t =
      if p.authority = "self" then { p with authority = did } else p

    (** Give a grant that names no collections the space type's declared
        ones (at token issuance). *)
    let with_default_collections (p : t) (collections : string list) : t =
      match (p.collection, collections) with
      | Some _, _ | None, [] -> p
      | None, cs -> { p with collection = Some cs }
  end

  (** Check [s] against the granular-scope grammar. Raises [Invalid]. *)
  let validate (s : t) : unit =
    match s.resource with
    | Atproto ->
        if s.positional <> None || s.params <> [] then
          fail "atproto scope takes no parameters"
    | Transition -> (
        match s.positional with
        | Some ("generic" | "chat.bsky" | "email") -> ()
        | Some other -> fail ("unknown transition scope " ^ other)
        | None -> fail "transition scope requires a positional value")
    | Repo ->
        List.iter
          (fun c ->
            if c <> "*" && String.length c > 0 && c.[String.length c - 1] = '*'
            then fail "repo collection globs are not allowed";
            if (not (is_wildcard c)) && not (Syntax.Syntax.is_valid_nsid c) then
              fail ("repo collection must be an NSID or *: " ^ c))
          (collections_of s);
        List.iter
          (fun a ->
            match a with
            | "create" | "update" | "delete" | "*" -> ()
            | other ->
                fail ("repo action must be create|update|delete: " ^ other))
          (params_get "action" s.params)
    | Rpc ->
        let lxms = lxm_of s in
        let auds = aud_of s in
        if lxms = [] then fail "rpc scope requires lxm";
        if auds = [] then fail "rpc scope requires aud";
        (match auds with
        | [ a ] when is_wildcard a || is_atproto_did_ref a -> ()
        | [ a ] -> fail ("rpc aud must be * or a DID with a #fragment: " ^ a)
        | _ -> fail "rpc scope takes a single aud");
        let lxm_star = List.exists is_wildcard lxms in
        let aud_star = List.exists is_wildcard auds in
        if lxm_star && aud_star then
          fail "rpc scope cannot wildcard both lxm and aud";
        List.iter
          (fun l ->
            if (not (is_wildcard l)) && not (Syntax.Syntax.is_valid_nsid l) then
              fail ("rpc lxm must be an NSID or *: " ^ l))
          lxms
    | Identity -> (
        match (s.positional, param_one "attr" s.params) with
        | Some a, _ | None, Some a ->
            if not (a = "*" || a = "handle") then
              fail ("identity attr must be handle or *: " ^ a)
        | None, None -> fail "identity scope requires attr")
    | Account -> (
        match (s.positional, param_one "attr" s.params) with
        | Some a, _ | None, Some a ->
            if not (List.mem a [ "email"; "repo"; "status" ]) then
              fail ("account attr must be email|repo|status: " ^ a)
        | None, None -> fail "account scope requires attr")
    | Include -> (
        List.iter
          (fun (k, _) ->
            if k <> "aud" && k <> "nsid" then
              fail ("unknown include scope parameter " ^ k))
          s.params;
        (match params_get "aud" s.params with
        | [] -> ()
        | [ a ] when is_atproto_did_ref a -> ()
        | [ a ] -> fail ("include aud must be a DID with a #fragment: " ^ a)
        | _ -> fail "include scope takes a single aud");
        match (s.positional, params_get "nsid" s.params) with
        | Some nsid, [] | None, [ nsid ] ->
            if not (Syntax.Syntax.is_valid_nsid nsid) then
              fail ("include positional must be an NSID: " ^ nsid)
        | Some _, _ :: _ -> fail "include scope names its NSID twice"
        | None, _ -> fail "include scope requires a permission-set NSID")
    | Other "space" -> ignore (Space.of_scope s)
    | Blob | Other _ -> ()

  (** Official [app.bsky.auth*] / [chat.bsky.authFullChatClient]
      permission-set NSIDs referenced by [include:]. *)
  let official_include_nsids =
    [
      "app.bsky.authCreatePosts";
      "app.bsky.authDeleteContent";
      "app.bsky.authFullApp";
      "app.bsky.authManageFeedDeclarations";
      "app.bsky.authManageLabelerService";
      "app.bsky.authManageModeration";
      "app.bsky.authManageNotifications";
      "app.bsky.authManageProfile";
      "app.bsky.authViewAll";
      "chat.bsky.authFullChatClient";
    ]

  (** Transitional DM grant ([transition:chat.bsky]). Privileged app
      passwords and the official social app still use this. *)
  let transition_chat = "transition:chat.bsky"

  (** Bundled permission-set NSID ([chat.bsky.authFullChatClient]). The
      pin expands to [listConvos] / [sendMessage] plus
      [chat.bsky.actor.declaration] — not a full leftover chat surface. *)
  let full_chat_client_nsid = "chat.bsky.authFullChatClient"

  (** Granular [include:] token for [full_chat_client_nsid]. *)
  let include_full_chat_client = "include:chat.bsky.authFullChatClient"

  (** Scope string for a public chat-capable client. [atproto] is
      mandatory; [transition:generic] is the usual PDS write grant;
      [transition:chat.bsky] is the transitional DM grant. Granular
      clients may declare [atproto include:chat.bsky.authFullChatClient]
      instead of the transition token. [Oauth.default_scope] does
      {e not} include chat. *)
  let default_chat_scope = "atproto transition:generic transition:chat.bsky"

  (** Granular alternative to [default_chat_scope] using the bundled
      permission-set. *)
  let full_chat_client_scope = "atproto include:chat.bsky.authFullChatClient"

  (** True when [scope] looks like a chat/DM grant ([chat.bsky],
      [bsky_chat], or [authFullChatClient]). Used to gate live DM
      tests and to decide whether a token can call hosted chat. *)
  let has_chat (scope : string) : bool =
    let s = String.lowercase_ascii scope in
    let contains needle =
      let n = String.length s and m = String.length needle in
      let rec aux i =
        if i + m > n then false
        else if String.sub s i m = needle then true
        else aux (i + 1)
      in
      aux 0
    in
    contains "chat.bsky" || contains "bsky_chat"
    || contains "authfullchatclient"

  (** True when [nsid] is a bundled official permission-set. *)
  let is_official_include (nsid : string) : bool =
    List.mem nsid official_include_nsids

  (** The permission-set NSID and [aud] of an [include] token
      ([include:<nsid>] or [include?nsid=<nsid>]). *)
  let include_of (s : t) : string * string option =
    match (s.positional, param_one "nsid" s.params) with
    | Some nsid, _ | None, Some nsid -> (nsid, param_one "aud" s.params)
    | None, None -> fail "include scope requires a permission-set NSID"

  let repo_actions = [ "create"; "update"; "delete" ]

  (* A permission-set entry read as upstream [LexPermissionSyntax] +
     [Parser.parse]: only the resource's own keys; multi-valued keys are
     non-empty arrays of valid strings, single keys plain strings. *)
  let lex_keys (p : Lexicon.Lexicon.permission) =
    List.filter (fun (k, _) -> k <> "type" && k <> "resource") p.fields

  let lex_multi keys k ~valid =
    match List.assoc_opt k keys with
    | None -> Some []
    | Some (`List (_ :: _ as xs)) ->
        let ss =
          List.filter_map
            (function `String s when valid s -> Some s | _ -> None)
            xs
        in
        if List.length ss = List.length xs then Some ss else None
    | Some _ -> None

  let normalize_multi xs =
    if List.length xs > 1 && List.mem "*" xs then [ "*" ]
    else List.sort_uniq String.compare xs

  let nsid_or_star x = is_wildcard x || Syntax.Syntax.is_valid_nsid x

  (** Expand one lexicon [permission] into granular scope tokens, with
      the rules upstream applies to a permission set ([IncludeScope]):

      - [repo]: [collection] (required) and [action] (a subset of
        create / update / delete; all when absent) only;
      - [rpc]: [lxm] (required) and [aud], which must be [*]; with
        [inheritAud: true] and no [aud], the [include:] token's [aud]
        (given here as [aud]) is used, and without one the permission is
        dropped;
      - [space]: see {!Space.of_permission};
      - with [include_nsid], every collection / method / space type must
        be under the set's authority ({!Space.is_parent_authority});
      - anything else (other resources, unknown keys, malformed values)
        is dropped.

      A [space] permission needs [include_nsid]. Results are one token
      per collection / method, which grants the same as upstream's
      combined token. *)
  let scopes_of_permission ?include_nsid ?aud (p : Lexicon.Lexicon.permission) :
      t list =
    let keys = lex_keys p in
    let only allowed = List.for_all (fun (k, _) -> List.mem k allowed) keys in
    let authorized nsids =
      match include_nsid with
      | None -> true
      | Some include_nsid ->
          List.for_all (Space.is_parent_authority ~include_nsid) nsids
    in
    match p.resource with
    | "repo" -> (
        match
          ( only [ "collection"; "action" ],
            lex_multi keys "collection" ~valid:nsid_or_star,
            lex_multi keys "action" ~valid:(fun a -> List.mem a repo_actions) )
        with
        | true, Some (_ :: _ as collections), Some actions
          when authorized collections ->
            let actions =
              List.filter
                (fun a -> actions = [] || List.mem a actions)
                repo_actions
            in
            let params =
              if List.length actions = List.length repo_actions then []
              else List.map (fun a -> ("action", a)) actions
            in
            List.map
              (fun c -> { resource = Repo; positional = Some c; params })
              (normalize_multi collections)
        | _ -> [])
    | "rpc" -> (
        let inherit_aud = List.assoc_opt "inheritAud" keys in
        let declared_aud = List.assoc_opt "aud" keys in
        let keys, aud =
          match (inherit_aud, declared_aud, aud) with
          | Some (`Bool true), None, Some a ->
              (List.remove_assoc "inheritAud" keys, Some a)
          | _, Some (`String a), _ when is_wildcard a -> (keys, Some a)
          | _ -> (keys, None)
        in
        match
          ( aud,
            List.for_all (fun (k, _) -> k = "lxm" || k = "aud") keys,
            lex_multi keys "lxm" ~valid:nsid_or_star )
        with
        | Some aud, true, Some (_ :: _ as lxms)
          when authorized lxms
               && not (is_wildcard aud && List.exists is_wildcard lxms) ->
            List.map
              (fun lxm ->
                {
                  resource = Rpc;
                  positional = Some lxm;
                  params = [ ("aud", aud) ];
                })
              (normalize_multi lxms)
        | _ -> [])
    | "space" -> (
        match include_nsid with
        | Some include_nsid ->
            Option.to_list
              (Option.map Space.to_scope (Space.of_permission ~include_nsid p))
        | None -> [])
    | _ -> []

  (** Expand a parsed permission-set, as an [include:] of [set.id] (with
      that token's [aud], if any) grants it. *)
  let expand_include ?aud (set : Lexicon.Lexicon.permission_set) : t list =
    List.concat_map
      (scopes_of_permission ?include_nsid:set.id ?aud)
      set.permissions

  (** Expand a bundled official permission-set NSID, or [None] if
      unknown. Pass the [include:] token's [aud] (e.g.
      [did:web:api.bsky.app#bsky_appview]): the official sets' [rpc]
      permissions inherit it, and are dropped without it. *)
  let expand_include_nsid ?aud (nsid : string) : t list option =
    match List.assoc_opt nsid Lexicon.Lexicon.official_lexicons with
    | None -> None
    | Some body ->
        let set =
          Lexicon.Lexicon.parse_permission_set (Yojson.Safe.from_string body)
        in
        Some
          (expand_include ?aud
             { set with id = Some (Option.value set.id ~default:nsid) })

  (** Parse and validate one scope token. Raises [Invalid]. *)
  let parse_one (raw : string) : t =
    let token = String.trim raw in
    if token = "" then fail "empty scope token";
    let head, query = split_once token '?' in
    let resource_s, positional = split_once head ':' in
    if resource_s = "" then fail "scope resource is empty";
    let s =
      {
        resource = resource_of_string resource_s;
        positional =
          (match positional with
          (* An empty positional still counts for [space:] (upstream
             rejects [space:?spaceType=...]). *)
          | Some p when p <> "" || resource_s = "space" -> Some (pct_decode p)
          | _ -> None);
        params = (match query with Some q -> parse_params q | None -> []);
      }
    in
    validate s;
    s

  let split_scopes (scope : string) : string list =
    String.split_on_char ' ' scope |> List.filter (fun t -> t <> "")

  (** Parse a space-separated scope string into validated tokens.
      Raises [Invalid] on empty tokens or illegal resource params.
      Does not require [atproto] — use [parse_and_require] for that. *)
  let parse (scope : string) : t list = List.map parse_one (split_scopes scope)

  (** Serialize one scope token ([resource[:positional][?k=v]]). *)
  let to_string (s : t) : string =
    let head =
      match s.positional with
      | Some p -> resource_name s.resource ^ ":" ^ pct_encode p
      | None -> resource_name s.resource
    in
    match s.params with
    | [] -> head
    | ps ->
        head ^ "?"
        ^ String.concat "&"
            (List.map (fun (k, v) -> pct_encode k ^ "=" ^ pct_encode v) ps)

  (** Space-separated serialization of [scopes]. *)
  let serialize (scopes : t list) : string =
    String.concat " " (List.map to_string scopes)

  (** True when [scopes] includes the mandatory [atproto] token. *)
  let has_atproto (scopes : t list) : bool =
    List.exists (fun s -> s.resource = Atproto) scopes

  (** Raise [Invalid] unless [scopes] includes [atproto]. *)
  let require_atproto (scopes : t list) : unit =
    if not (has_atproto scopes) then fail "scope list must include atproto"

  let token_set scope = split_scopes scope |> List.sort_uniq String.compare

  (** True when every token in [requested] appears in [declared]. *)
  let is_subset ~requested ~declared =
    let dec = token_set declared in
    List.for_all (fun t -> List.mem t dec) (split_scopes requested)

  (** [parse] then [require_atproto]. Raises [Invalid] if [atproto] is missing. *)
  let parse_and_require (scope : string) : t list =
    let scopes = parse scope in
    require_atproto scopes;
    scopes
end
