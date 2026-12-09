(** AT URI scheme — public records ([at://],
    {{:https://atproto.com/specs/at-uri-scheme}AT URI spec}) and
    {e experimental} space URIs ([at:space/], permissioned data as
    merged in bluesky-social/atproto#6031).

    Public URIs stay in {!Uri} (at most two path segments). Space URIs
    are in {!module-Space}. {!classify} routes on the [at:space/]
    prefix. *)

module Uri = struct
  type t = {
    authority : string;
    collection : string option;
    rkey : string option;
    query : (string * string) list option;
    fragment : string option;
  }

  (* Legacy record kept so existing sample tests and callers still type-check. *)
  type uri = {
    host : string;
    path_name : string;
    hash : string;
    search_params : (string * string) list option;
  }

  (** Convert an AT URI to the legacy [uri] record ([host] / [path_name] /
      [hash]). *)
  let to_legacy (u : t) : uri =
    {
      host = u.authority;
      path_name = Option.value ~default:"" u.collection;
      hash = Option.value ~default:"" u.rkey;
      search_params = u.query;
    }

  (** Convert a legacy [uri] record to an AT URI ([fragment] is [None]). *)
  let of_legacy (u : uri) : t =
    {
      authority = u.host;
      collection = (if u.path_name = "" then None else Some u.path_name);
      rkey = (if u.hash = "" then None else Some u.hash);
      query = u.search_params;
      fragment = None;
    }

  let split_once s sep =
    match String.index_opt s sep with
    | None -> (s, None)
    | Some i ->
        (String.sub s 0 i, Some (String.sub s (i + 1) (String.length s - i - 1)))

  let parse_query q =
    if q = "" then None
    else
      let pairs =
        String.split_on_char '&' q
        |> List.filter (fun p -> p <> "")
        |> List.map (fun p ->
               match split_once p '=' with
               | k, Some v -> (k, v)
               | k, None -> (k, ""))
      in
      Some pairs

  (** Parse an [at://] URI. Fails on a missing [at://] prefix, empty
      authority, trailing slash, or more than two path segments. *)
  let of_string (raw : string) : t =
    let s =
      if String.length raw >= 5 && String.sub raw 0 5 = "at://" then
        String.sub raw 5 (String.length raw - 5)
      else failwith "Uri.of_string: AT URIs must start with at://"
    in
    if s = "" then failwith "Uri.of_string: empty authority";
    let rest, fragment =
      match String.index_opt s '#' with
      | None -> (s, None)
      | Some i ->
          ( String.sub s 0 i,
            Some (String.sub s (i + 1) (String.length s - i - 1)) )
    in
    let rest, query =
      match String.index_opt rest '?' with
      | None -> (rest, None)
      | Some i ->
          ( String.sub rest 0 i,
            parse_query (String.sub rest (i + 1) (String.length rest - i - 1))
          )
    in
    if rest = "" then failwith "Uri.of_string: empty authority";
    if rest.[String.length rest - 1] = '/' && String.length rest > 0 then
      (* trailing slash after authority-only is invalid; also reject trailing slash generally *)
      if String.contains rest '/' && rest.[String.length rest - 1] = '/' then
        failwith "Uri.of_string: trailing slash is not allowed";
    let authority, path =
      match String.index_opt rest '/' with
      | None -> (rest, None)
      | Some i ->
          ( String.sub rest 0 i,
            Some (String.sub rest (i + 1) (String.length rest - i - 1)) )
    in
    if authority = "" then failwith "Uri.of_string: empty authority";
    let collection, rkey =
      match path with
      | None | Some "" -> (None, None)
      | Some p -> (
          match String.index_opt p '/' with
          | None -> (Some p, None)
          | Some i ->
              let col = String.sub p 0 i in
              let rkey = String.sub p (i + 1) (String.length p - i - 1) in
              if String.contains rkey '/' then
                failwith "Uri.of_string: more than two path segments";
              (Some col, Some rkey))
    in
    { authority; collection; rkey; query; fragment }

  (** Serialize [u] as
      [at://authority[/collection[/rkey]][?query][#fragment]]. *)
  let to_string (u : t) : string =
    let buf = Buffer.create 64 in
    Buffer.add_string buf "at://";
    Buffer.add_string buf u.authority;
    (match u.collection with
    | Some c -> (
        Buffer.add_char buf '/';
        Buffer.add_string buf c;
        match u.rkey with
        | Some r ->
            Buffer.add_char buf '/';
            Buffer.add_string buf r
        | None -> ())
    | None -> ());
    (match u.query with
    | Some pairs ->
        Buffer.add_char buf '?';
        Buffer.add_string buf
          (String.concat "&" (List.map (fun (k, v) -> k ^ "=" ^ v) pairs))
    | None -> ());
    (match u.fragment with
    | Some f ->
        Buffer.add_char buf '#';
        Buffer.add_string buf f
    | None -> ());
    Buffer.contents buf

  (** Build an AT URI for [authority] (DID or handle), optional
      [collection] NSID, and optional record key [rkey]. *)
  let record ?(collection = "") ?(rkey = "") (authority : string) : t =
    {
      authority;
      collection = (if collection = "" then None else Some collection);
      rkey = (if rkey = "" then None else Some rkey);
      query = None;
      fragment = None;
    }
end

(** Space URIs ({e experimental}): AT Protocol permissioned data /
    spaces, as merged into the reference PDS in
    {{:https://github.com/bluesky-social/atproto/pull/6031}bluesky-social/atproto#6031}
    (proposal
    {{:https://github.com/bluesky-social/proposals/tree/main/0016-permissioned-data}0016}).

    A space URI reuses the [at] scheme with a [space/] prefix in place
    of the [//] authority. Both the space authority and the author are
    DIDs (never handles):

    {[
      Space:  at:space/{spaceDid}/{spaceType}/{skey}
      Record: at:space/{spaceDid}/{spaceType}/{skey}/{authorDid}/{collection}/{rkey}
    ]}

    The three-part form is the lexicon [space-ref] string format.
    [{skey}] and [{rkey}] follow record-key syntax; [{spaceType}] and
    [{collection}] are NSIDs.

    The draft form [at://{spaceDid}/space/{spaceType}/{skey}] used before
    #6031 is {b not} a space URI, and is rejected as a public AT URI too
    (too many path segments), as by upstream strict validation. *)
module Space : sig
  type space = { space_did : string; space_type : string; skey : string }

  type record = {
    space_did : string;
    space_type : string;
    skey : string;
    author_did : string;
    collection : string;
    rkey : string;
  }

  type t = Space of space | Record of record

  exception Invalid of string

  val prefix : string
  (** ["at:space/"]. *)

  val is_space_uri : string -> bool
  (** True when [s] starts with [at:space/]. Does not fully validate. *)

  val of_string : string -> t
  (** Parse a space ref or a space record URI. Raises [Invalid] on a
      missing [at:space/] prefix, a segment count other than 3 or 6, a
      query, fragment, or trailing slash, or a component that fails DID
      / NSID / record-key syntax. *)

  val of_string_with_fragment : string -> t * string option
  (** Like {!of_string}, also accepting a [#/...] fragment: an RFC 6901
      JSON pointer, returned percent-decoded (as upstream
      [parseAtUriString]). Raises [Invalid] on a malformed fragment or a
      URI over 8192 characters. *)

  val to_string : t -> string

  val space : space_did:string -> space_type:string -> skey:string -> t
  (** Build [at:space/{spaceDid}/{spaceType}/{skey}]. Validates
      components. *)

  val record :
    space_did:string ->
    space_type:string ->
    skey:string ->
    author_did:string ->
    collection:string ->
    rkey:string ->
    t
  (** Build a space record URI. Validates components. *)

  val space_of : t -> space
  (** Space triple from either a space ref or a record URI. *)

  val is_record : t -> bool

  val is_space_ref : string -> bool
  (** True when [s] is a valid three-part space ref (the [space-ref]
      lexicon string format). A record URI is not a space ref. *)

  val ref_of_string : string -> space
  (** Parse a space ref (three-part form only). Raises [Invalid]. *)

  val ref_to_string : space -> string
  (** Serialize a space triple as a space ref. *)

  val record_uri :
    space -> author_did:string -> collection:string -> rkey:string -> string
  (** [at:space/.../{authorDid}/{collection}/{rkey}] for a record in
      [space]. Validates components. *)
end = struct
  type space = { space_did : string; space_type : string; skey : string }

  type record = {
    space_did : string;
    space_type : string;
    skey : string;
    author_did : string;
    collection : string;
    rkey : string;
  }

  type t = Space of space | Record of record

  exception Invalid of string

  let prefix = "at:space/"
  let fail msg = raise (Invalid msg)

  let ensure_did what s =
    if not (Syntax.Syntax.is_valid_did s) then
      fail ("invalid " ^ what ^ " DID " ^ s)

  let ensure_nsid what s =
    if not (Syntax.Syntax.is_valid_nsid s) then
      fail ("invalid " ^ what ^ " NSID " ^ s)

  let ensure_key what s =
    if not (Syntax.Syntax.is_valid_record_key s) then
      fail ("invalid " ^ what ^ " " ^ s)

  let is_space_uri (raw : string) : bool =
    let n = String.length prefix in
    String.length raw >= n && String.sub raw 0 n = prefix

  let space ~space_did ~space_type ~skey : t =
    ensure_did "space authority" space_did;
    ensure_nsid "space type" space_type;
    ensure_key "skey" skey;
    Space { space_did; space_type; skey }

  let record ~space_did ~space_type ~skey ~author_did ~collection ~rkey : t =
    ensure_did "space authority" space_did;
    ensure_nsid "space type" space_type;
    ensure_key "skey" skey;
    ensure_did "author" author_did;
    ensure_nsid "collection" collection;
    ensure_key "rkey" rkey;
    Record { space_did; space_type; skey; author_did; collection; rkey }

  let of_string (raw : string) : t =
    if not (is_space_uri raw) then fail "space URIs must start with at:space/";
    if String.contains raw '?' then fail "query is not allowed on space URIs";
    if String.contains raw '#' then fail "fragment is not allowed on space URIs";
    if String.exists (fun c -> c = ' ' || c = '\t' || c = '\n' || c = '\r') raw
    then fail "space URIs can not contain whitespace";
    let n = String.length prefix in
    let rest = String.sub raw n (String.length raw - n) in
    if rest <> "" && rest.[String.length rest - 1] = '/' then
      fail "trailing slash is not allowed";
    let parts = String.split_on_char '/' rest in
    if List.exists (fun p -> p = "") parts then fail "empty path segment";
    match parts with
    | [ space_did; space_type; skey ] -> space ~space_did ~space_type ~skey
    | [ space_did; space_type; skey; author_did; collection; rkey ] ->
        record ~space_did ~space_type ~skey ~author_did ~collection ~rkey
    | _ ->
        fail
          "space URI must be at:space/{did}/{type}/{skey} or \
           at:space/{did}/{type}/{skey}/{author}/{collection}/{rkey}"

  let max_length = 8192

  let is_pointer_char c =
    (c >= 'a' && c <= 'z')
    || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9')
    || String.contains "._~:@!$&')(*+,;=%[]/-" c

  let of_string_with_fragment (raw : string) =
    if String.length raw > max_length then fail "space URI is too long";
    match String.index_opt raw '#' with
    | None -> (of_string raw, None)
    | Some i ->
        let frag = String.sub raw (i + 1) (String.length raw - i - 1) in
        if
          frag = ""
          || frag.[0] <> '/'
          || not (String.for_all is_pointer_char frag)
        then fail "invalid fragment: expected a JSON pointer";
        (* As [decodeURIComponent]: every [%] starts two hex digits, and
           the result is UTF-8. *)
        let is_hex c =
          (c >= '0' && c <= '9')
          || (c >= 'a' && c <= 'f')
          || (c >= 'A' && c <= 'F')
        in
        let rec escapes_ok j =
          match String.index_from_opt frag j '%' with
          | None -> true
          | Some k ->
              k + 2 < String.length frag
              && is_hex frag.[k + 1]
              && is_hex frag.[k + 2]
              && escapes_ok (k + 3)
        in
        if not (escapes_ok 0) then fail "invalid fragment: bad percent-encoding";
        let b = Buffer.create (String.length frag) in
        let rec decode j =
          if j < String.length frag then
            if frag.[j] = '%' then (
              Buffer.add_char b
                (Char.chr (int_of_string ("0x" ^ String.sub frag (j + 1) 2)));
              decode (j + 3))
            else (
              Buffer.add_char b frag.[j];
              decode (j + 1))
        in
        decode 0;
        let decoded = Buffer.contents b in
        if not (String.is_valid_utf_8 decoded) then
          fail "invalid fragment: bad percent-encoding";
        (of_string (String.sub raw 0 i), Some decoded)

  let ref_to_string (s : space) =
    prefix ^ s.space_did ^ "/" ^ s.space_type ^ "/" ^ s.skey

  let to_string = function
    | Space s -> ref_to_string s
    | Record r ->
        prefix ^ r.space_did ^ "/" ^ r.space_type ^ "/" ^ r.skey ^ "/"
        ^ r.author_did ^ "/" ^ r.collection ^ "/" ^ r.rkey

  let space_of = function
    | Space s -> s
    | Record r ->
        { space_did = r.space_did; space_type = r.space_type; skey = r.skey }

  let is_record = function Record _ -> true | Space _ -> false

  let ref_of_string raw =
    match of_string raw with
    | Space s -> s
    | Record _ -> fail "expected a space ref, got a space record URI"

  let is_space_ref raw =
    match of_string raw with
    | Space _ -> true
    | Record _ -> false
    | exception Invalid _ -> false

  let record_uri (s : space) ~author_did ~collection ~rkey =
    to_string
      (record ~space_did:s.space_did ~space_type:s.space_type ~skey:s.skey
         ~author_did ~collection ~rkey)
end

type classified = Public of Uri.t | Space of Space.t

(** Route [raw] to {!module-Space} when it starts with [at:space/],
    otherwise to the public {!Uri} parser. *)
let classify (raw : string) : classified =
  if Space.is_space_uri raw then Space (Space.of_string raw)
  else Public (Uri.of_string raw)
