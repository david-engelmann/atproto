(** [app.bsky.richtext.facet] — mention, link, and tag parse/serialize. *)
module Facet = struct
  type facet_index = { byte_end : int; byte_start : int }
  type mention_feature = { did : string; mention_type : string }
  type link_feature = { uri : string; cid : string; link_type : string }
  type tag_feature = { tag : string; tag_type : string }

  type mention_facet = {
    facet_type : string;
    facet_index : facet_index;
    features : mention_feature list;
  }

  type link_facet = { facet_index : facet_index; features : link_feature list }
  type tag_facet = { facet_index : facet_index; features : tag_feature list }

  type facet =
    [ `Mention of mention_facet | `Link of link_facet | `Tag of tag_facet ]

  let string_member json field =
    match Yojson.Safe.Util.member field json with `String s -> s | _ -> ""

  let parse_link_feature json : link_feature =
    let uri = string_member json "uri" in
    let cid = string_member json "cid" in
    let link_type = string_member json "$type" in
    { uri; cid; link_type }

  let parse_mention_feature json : mention_feature =
    let did = string_member json "did" in
    let mention_type = string_member json "$type" in
    { did; mention_type }

  let parse_tag_feature json : tag_feature =
    let tag = string_member json "tag" in
    let tag_type = string_member json "$type" in
    { tag; tag_type }

  let parse_facet_index json : facet_index =
    let open Yojson.Safe.Util in
    let byte_end = match json |> member "byteEnd" with `Int n -> n | _ -> 0 in
    let byte_start =
      match json |> member "byteStart" with `Int n -> n | _ -> 0
    in
    { byte_end; byte_start }

  let convert_body_to_json (body : string) : Yojson.Safe.t =
    let json = Yojson.Safe.from_string body in
    json

  let feature_type json = string_member json "$type"

  let is_type suffix json =
    let t = feature_type json in
    let n = String.length suffix in
    String.length t >= n && String.sub t (String.length t - n) n = suffix

  let parse_facet json : facet =
    let open Yojson.Safe.Util in
    let facet_index = json |> member "index" |> parse_facet_index in
    let features_json =
      match json |> member "features" with `List xs -> xs | _ -> []
    in
    let first = match features_json with hd :: _ -> hd | [] -> `Null in
    if is_type "#mention" first || is_type "mention" first then
      let facet_type = string_member json "$type" in
      let features = List.map parse_mention_feature features_json in
      `Mention { facet_type; facet_index; features }
    else if is_type "#tag" first || is_type "tag" first then
      let features = List.map parse_tag_feature features_json in
      `Tag { facet_index; features }
    else
      let features = List.map parse_link_feature features_json in
      `Link { facet_index; features }

  let index_to_json (i : facet_index) : Yojson.Safe.t =
    `Assoc [ ("byteStart", `Int i.byte_start); ("byteEnd", `Int i.byte_end) ]

  let mention_feature_to_json (f : mention_feature) : Yojson.Safe.t =
    `Assoc
      [
        ( "$type",
          `String
            (if f.mention_type = "" then "app.bsky.richtext.facet#mention"
             else f.mention_type) );
        ("did", `String f.did);
      ]

  let link_feature_to_json (f : link_feature) : Yojson.Safe.t =
    let fields =
      [
        ( "$type",
          `String
            (if f.link_type = "" then "app.bsky.richtext.facet#link"
             else f.link_type) );
        ("uri", `String f.uri);
      ]
      @ if f.cid = "" then [] else [ ("cid", `String f.cid) ]
    in
    `Assoc fields

  let tag_feature_to_json (f : tag_feature) : Yojson.Safe.t =
    `Assoc
      [
        ( "$type",
          `String
            (if f.tag_type = "" then "app.bsky.richtext.facet#tag"
             else f.tag_type) );
        ("tag", `String f.tag);
      ]

  let facet_to_json (f : facet) : Yojson.Safe.t =
    match f with
    | `Mention m ->
        let fields =
          [ ("index", index_to_json m.facet_index) ]
          @ (if m.facet_type = "" then []
             else [ ("$type", `String m.facet_type) ])
          @ [
              ("features", `List (List.map mention_feature_to_json m.features));
            ]
        in
        `Assoc fields
    | `Link l ->
        `Assoc
          [
            ("index", index_to_json l.facet_index);
            ("features", `List (List.map link_feature_to_json l.features));
          ]
    | `Tag t ->
        `Assoc
          [
            ("index", index_to_json t.facet_index);
            ("features", `List (List.map tag_feature_to_json t.features));
          ]

  let facets_to_json (fs : facet list) : Yojson.Safe.t =
    `List (List.map facet_to_json fs)

  (** Mention facet for [did] covering UTF-8 bytes from [byte_start]
      (inclusive) to [byte_end] (exclusive). *)
  let mention ~byte_start ~byte_end did : facet =
    `Mention
      {
        facet_type = "";
        facet_index = { byte_start; byte_end };
        features = [ { did; mention_type = "app.bsky.richtext.facet#mention" } ];
      }

  (** Link facet for [uri] covering UTF-8 bytes from [byte_start]
      (inclusive) to [byte_end] (exclusive). *)
  let link ~byte_start ~byte_end uri : facet =
    `Link
      {
        facet_index = { byte_start; byte_end };
        features =
          [ { uri; cid = ""; link_type = "app.bsky.richtext.facet#link" } ];
      }

  (** Tag facet for [tag] covering UTF-8 bytes from [byte_start]
      (inclusive) to [byte_end] (exclusive). *)
  let tag ~byte_start ~byte_end tag : facet =
    `Tag
      {
        facet_index = { byte_start; byte_end };
        features = [ { tag; tag_type = "app.bsky.richtext.facet#tag" } ];
      }

  (* ---- Detection ---- *)

  (* Byte length of the whitespace code point at [i] (JavaScript [\s]),
     or 0. *)
  let space_len (text : string) (i : int) : int =
    let n = String.length text in
    let at k b = i + k < n && text.[i + k] = b in
    if i >= n then 0
    else
      match text.[i] with
      | ' ' | '\t' | '\n' | '\r' | '\x0b' | '\x0c' -> 1
      | '\xC2' when at 1 '\xA0' -> 2
      | '\xE1' when at 1 '\x9A' && at 2 '\x80' -> 3
      | '\xE2'
        when at 1 '\x80'
             && i + 2 < n
             &&
             let c = Char.code text.[i + 2] in
             (c >= 0x80 && c <= 0x8A) || c = 0xA8 || c = 0xA9 || c = 0xAF ->
          3
      | '\xE2' when at 1 '\x81' && at 2 '\x9F' -> 3
      | '\xE3' when at 1 '\x80' && at 2 '\x80' -> 3
      | '\xEF' when at 1 '\xBB' && at 2 '\xBF' -> 3
      | _ -> 0

  (* True when a whitespace code point ends just before byte [i]. *)
  let space_before (text : string) (i : int) : bool =
    List.exists (fun k -> i - k >= 0 && space_len text (i - k) = k) [ 1; 2; 3 ]

  let token_end (text : string) (i : int) : int =
    let n = String.length text in
    let rec go j = if j >= n || space_len text j > 0 then j else go (j + 1) in
    go i

  let starts_with_ci (text : string) (i : int) (p : string) : bool =
    let m = String.length p in
    i + m <= String.length text
    && String.lowercase_ascii (String.sub text i m) = p

  (* ASCII characters of Unicode category P (punctuation). *)
  let is_ascii_punct = function
    | '!' | '"' | '#' | '%' | '&' | '\'' | '(' | ')' | '*' | ',' | '-' | '.'
    | '/' | ':' | ';' | '?' | '@' | '[' | '\\' | ']' | '_' | '{' | '}' ->
        true
    | _ -> false

  let is_handle_char = function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '.' | '-' -> true
    | _ -> false

  (* Code points in a hashtag body that end it, as upstream: soft hyphen,
     word joiner, hair space, zero-width (non-)joiners, and U+20E2. *)
  let tag_break_len (text : string) (i : int) : int =
    let n = String.length text in
    let at k b = i + k < n && text.[i + k] = b in
    if i >= n then 0
    else
      match text.[i] with
      | '\xC2' when at 1 '\xAD' -> 2
      | '\xE2' when at 1 '\x81' && at 2 '\xA0' -> 3
      | '\xE2'
        when at 1 '\x80'
             && i + 2 < n
             &&
             let c = Char.code text.[i + 2] in
             c >= 0x8A && c <= 0x8D ->
          3
      | '\xE2' when at 1 '\x83' && at 2 '\xA2' -> 3
      | _ -> 0

  (* Length in UTF-16 code units, as JavaScript's [String.length]
     counts it: a code point above U+FFFF (a 4-byte UTF-8 sequence)
     counts 2. *)
  let utf16_length (s : string) : int =
    let n = ref 0 in
    String.iter
      (fun c ->
        let b = Char.code c in
        if b land 0xC0 <> 0x80 then incr n;
        if b >= 0xF0 then incr n)
      s;
    !n

  let detect_link text i =
    if
      (i = 0 || space_before text i || text.[i - 1] = '(')
      (* The app matches the scheme case-insensitively but then keeps
         only URIs that start with a lowercase [http]. *)
      && i + 4 <= String.length text
      && String.sub text i 4 = "http"
      && (starts_with_ci text (i + 4) "s://"
         || starts_with_ci text (i + 4) "://")
    then
      let scheme = if starts_with_ci text (i + 4) "s://" then 8 else 7 in
      let j = token_end text i in
      let uri = String.sub text i (j - i) in
      let uri =
        let m = String.length uri in
        if m > 0 && String.contains ".,;:!?" uri.[m - 1] then
          String.sub uri 0 (m - 1)
        else uri
      in
      let uri =
        let m = String.length uri in
        if m > 0 && uri.[m - 1] = ')' && not (String.contains uri '(') then
          String.sub uri 0 (m - 1)
        else uri
      in
      if String.length uri > scheme then
        Some (link ~byte_start:i ~byte_end:(i + String.length uri) uri, j)
      else None
    else None

  let detect_mention ~resolve_handle text i =
    if text.[i] = '@' && (i = 0 || space_before text i || text.[i - 1] = '(')
    then
      let n = String.length text in
      let rec go j =
        if j < n && is_handle_char text.[j] then go (j + 1) else j
      in
      let run_end = go (i + 1) in
      let rec trim j =
        if j > i + 1 && (text.[j - 1] = '.' || text.[j - 1] = '-') then
          trim (j - 1)
        else j
      in
      let j = trim run_end in
      let handle = String.sub text (i + 1) (j - i - 1) in
      (* An [_] right after the handle characters leaves the app's
         [\b] no boundary but one after a [.] or [-], so it finds no
         handle. *)
      if
        handle = ""
        || (run_end < n && text.[run_end] = '_')
        || not (Syntax.Syntax.is_valid_handle handle)
      then None
      else
        match resolve_handle handle with
        | Some did -> Some (mention ~byte_start:i ~byte_end:j did, j)
        | None -> None
    else None

  let detect_tag text i =
    let hash_len =
      if text.[i] = '#' then 1
      else if starts_with_ci text i "\xEF\xBC\x83" then 3
      else 0
    in
    if hash_len > 0 && (i = 0 || space_before text i) then
      let k = i + hash_len in
      if starts_with_ci text k "\xEF\xB8\x8F" then None
      else
        let n = String.length text in
        let rec go j =
          if j >= n || space_len text j > 0 || tag_break_len text j > 0 then j
          else go (j + 1)
        in
        let j = go k in
        let rec trim j =
          if j > k && is_ascii_punct text.[j - 1] then trim (j - 1) else j
        in
        let e = trim j in
        let body = String.sub text k (e - k) in
        let has_word =
          String.exists
            (fun c -> not (is_ascii_punct c || (c >= '0' && c <= '9')))
            body
        in
        if body = "" || (not has_word) || utf16_length body > 64 then None
        else Some (tag ~byte_start:i ~byte_end:e body, j)
    else None

  (** Links, hashtags, and mentions in [text], as facets with UTF-8 byte
      offsets, in order. The rules follow the Bluesky app's
      [detectFacets], with the differences noted below.

      {ul
      {- A link starts with [http://] or [https://] (lowercase [http])
         and runs to the next whitespace, less one trailing
         [. , ; : ! ?] and an unmatched [)]. Unlike the app, a bare
         domain such as [example.com] is not linked.}
      {- A hashtag is [#] (or [＃]) and up to 64 UTF-16 code units that
         are not all digits and punctuation, less trailing punctuation.
         Unlike the app, only ASCII punctuation counts as punctuation.}
      {- A mention is [@handle]. It becomes a facet only when
         [resolve_handle] returns the handle's DID; without
         [resolve_handle] mentions stay plain text. Pass
         [fun h -> try Some (Identity.resolve_handle h).did with _ -> None]
         to look handles up.}}

      Links and mentions may follow whitespace or [(]; hashtags follow
      whitespace. Use the result as [Records.post ~facets]. *)
  let detect ?(resolve_handle = fun _ -> None) (text : string) : facet list =
    let n = String.length text in
    let rec go i acc =
      if i >= n then List.rev acc
      else
        let found =
          match detect_link text i with
          | Some _ as r -> r
          | None -> (
              match detect_mention ~resolve_handle text i with
              | Some _ as r -> r
              | None -> detect_tag text i)
        in
        match found with
        | Some (f, next) -> go (max next (i + 1)) (f :: acc)
        | None -> go (i + 1) acc
    in
    go 0 []

  (** [(byte_start, byte_end)] of a facet. *)
  let byte_range : facet -> int * int = function
    | `Mention m -> (m.facet_index.byte_start, m.facet_index.byte_end)
    | `Link l -> (l.facet_index.byte_start, l.facet_index.byte_end)
    | `Tag t -> (t.facet_index.byte_start, t.facet_index.byte_end)
end
