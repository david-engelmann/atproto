(** HTTP Structured Field Values
    ({{:https://www.rfc-editor.org/rfc/rfc9651}RFC 9651}), the subset
    that RFC 9421 HTTP message signatures and atproto space MACs use:
    dictionaries, inner lists, items with parameters, and the bare item
    types integer, decimal, string, token, byte sequence, and boolean.
    Dates and display strings are rejected.

    Serialization is canonical (RFC 9651 §4.1): a parsed field
    re-serializes to the form a signature base covers. *)
module Structured_field : sig
  type bare_item =
    | Integer of int
    | Decimal of float
    | String of string
    | Token of string
    | Bytes of string  (** Raw bytes; serialized as padded base64. *)
    | Boolean of bool

  type params = (string * bare_item) list
  type item = bare_item * params
  type inner_list = item list * params
  type member = Item of item | Inner_list of inner_list
  type dictionary = (string * member) list

  exception Parse_error of string
  exception Serialize_error of string

  val parse_dictionary : string -> dictionary
  val parse_item : string -> item
  val parse_list : string -> member list
  val serialize_bare_item : bare_item -> string
  val serialize_params : params -> string
  val serialize_item : item -> string
  val serialize_inner_list : inner_list -> string
  val serialize_dictionary : dictionary -> string

  val reserialize_dictionary : string -> string
  (** Parse a dictionary field and serialize it again, as an RFC 9421
      [;sf] component covers it: canonical, except that byte sequences
      keep the base64 text they were received with (as the reference
      [structured-headers] implementation does). Raises [Parse_error]. *)

  val find : string -> (string * 'a) list -> 'a option
  (** Last value under [key] in an association list (dictionary or
      parameters). Parsing already overwrites duplicates in place. *)
end = struct
  type bare_item =
    | Integer of int
    | Decimal of float
    | String of string
    | Token of string
    | Bytes of string
    | Boolean of bool

  type params = (string * bare_item) list
  type item = bare_item * params
  type inner_list = item list * params
  type member = Item of item | Inner_list of inner_list
  type dictionary = (string * member) list

  exception Parse_error of string
  exception Serialize_error of string

  let perr msg = raise (Parse_error msg)
  let serr msg = raise (Serialize_error msg)

  let find key xs =
    List.fold_left (fun acc (k, v) -> if k = key then Some v else acc) None xs

  (* Insert or overwrite in place (RFC 9651 §4.2.2 / §4.2.3.2). *)
  let set key v xs =
    if List.exists (fun (k, _) -> k = key) xs then
      List.map (fun (k, x) -> if k = key then (k, v) else (k, x)) xs
    else xs @ [ (key, v) ]

  let is_digit c = c >= '0' && c <= '9'
  let is_lcalpha c = c >= 'a' && c <= 'z'
  let is_alpha c = is_lcalpha c || (c >= 'A' && c <= 'Z')

  let is_tchar c =
    is_alpha c || is_digit c || String.contains "!#$%&'*+-.^_`|~" c

  let is_key_char c =
    is_lcalpha c || is_digit c || c = '_' || c = '-' || c = '.' || c = '*'

  let is_b64_char c = is_alpha c || is_digit c || c = '+' || c = '/' || c = '='

  (* ---- Serialization (RFC 9651 §4.1) ---- *)

  let serialize_key k =
    if
      k = ""
      || (not (is_lcalpha k.[0] || k.[0] = '*'))
      || not (String.for_all is_key_char k)
    then serr ("invalid key: " ^ k);
    k

  (* [verbatim]: [Bytes] holds base64 text as received (see
     [reserialize_dictionary]). *)
  let serialize_bare_item_v ~verbatim = function
    | Integer n ->
        if n < -999_999_999_999_999 || n > 999_999_999_999_999 then
          serr "integer out of range";
        string_of_int n
    | Decimal f ->
        let r = Float.round (f *. 1000.) /. 1000. in
        if Float.abs r >= 1e12 then serr "decimal out of range";
        let s = Printf.sprintf "%.3f" r in
        (* Drop trailing zeros but keep one fractional digit. *)
        let len = ref (String.length s) in
        while !len > 0 && s.[!len - 1] = '0' && s.[!len - 2] <> '.' do
          decr len
        done;
        String.sub s 0 !len
    | String s ->
        let b = Buffer.create (String.length s + 2) in
        Buffer.add_char b '"';
        String.iter
          (fun c ->
            if c < '\x20' || c > '\x7e' then serr "non-printable string";
            if c = '"' || c = '\\' then Buffer.add_char b '\\';
            Buffer.add_char b c)
          s;
        Buffer.add_char b '"';
        Buffer.contents b
    | Token t ->
        if
          t = ""
          || (not (is_alpha t.[0] || t.[0] = '*'))
          || not (String.for_all (fun c -> is_tchar c || c = ':' || c = '/') t)
        then serr ("invalid token: " ^ t);
        t
    | Bytes b64 when verbatim -> ":" ^ b64 ^ ":"
    | Bytes raw -> ":" ^ Base64url.Base64url.encode_std ~pad:true raw ^ ":"
    | Boolean true -> "?1"
    | Boolean false -> "?0"

  let serialize_params_v ~verbatim (ps : params) =
    String.concat ""
      (List.map
         (fun (k, v) ->
           ";" ^ serialize_key k
           ^
           match v with
           | Boolean true -> ""
           | v -> "=" ^ serialize_bare_item_v ~verbatim v)
         ps)

  let serialize_item_v ~verbatim ((v, ps) : item) =
    serialize_bare_item_v ~verbatim v ^ serialize_params_v ~verbatim ps

  let serialize_inner_list_v ~verbatim ((items, ps) : inner_list) =
    "("
    ^ String.concat " " (List.map (serialize_item_v ~verbatim) items)
    ^ ")"
    ^ serialize_params_v ~verbatim ps

  let serialize_dictionary_v ~verbatim (d : dictionary) =
    String.concat ", "
      (List.map
         (fun (k, m) ->
           serialize_key k
           ^
           match m with
           | Item (Boolean true, ps) -> serialize_params_v ~verbatim ps
           | Item it -> "=" ^ serialize_item_v ~verbatim it
           | Inner_list il -> "=" ^ serialize_inner_list_v ~verbatim il)
         d)

  let serialize_bare_item = serialize_bare_item_v ~verbatim:false
  let serialize_params = serialize_params_v ~verbatim:false
  let serialize_item = serialize_item_v ~verbatim:false
  let serialize_inner_list = serialize_inner_list_v ~verbatim:false
  let serialize_dictionary = serialize_dictionary_v ~verbatim:false

  (* ---- Parsing (RFC 9651 §4.2) ---- *)

  type cursor = { s : string; mutable i : int; verbatim : bool }

  let peek c = if c.i < String.length c.s then Some c.s.[c.i] else None
  let eof c = c.i >= String.length c.s
  let advance c = c.i <- c.i + 1

  let skip_sp c =
    while peek c = Some ' ' do
      advance c
    done

  let skip_ows c =
    while peek c = Some ' ' || peek c = Some '\t' do
      advance c
    done

  let parse_key c =
    match peek c with
    | Some ch when is_lcalpha ch || ch = '*' ->
        let start = c.i in
        while match peek c with Some ch -> is_key_char ch | None -> false do
          advance c
        done;
        String.sub c.s start (c.i - start)
    | _ -> perr "expected key"

  let parse_number c =
    let neg = peek c = Some '-' in
    if neg then advance c;
    (match peek c with
    | Some ch when is_digit ch -> ()
    | _ -> perr "expected digit");
    let start = c.i in
    let is_decimal = ref false in
    let continue = ref true in
    while !continue do
      match peek c with
      | Some ch when is_digit ch -> advance c
      | Some '.' when not !is_decimal ->
          if c.i - start > 12 then perr "decimal integer part too long";
          is_decimal := true;
          advance c
      | _ -> continue := false
    done;
    let num = String.sub c.s start (c.i - start) in
    if !is_decimal then (
      let dot = String.index num '.' in
      let frac = String.length num - dot - 1 in
      if frac < 1 || frac > 3 then perr "decimal fraction must be 1-3 digits";
      let f = float_of_string num in
      Decimal (if neg then -.f else f))
    else (
      if String.length num > 15 then perr "integer too long";
      let n = int_of_string num in
      Integer (if neg then -n else n))

  let parse_string c =
    advance c;
    let b = Buffer.create 16 in
    let rec go () =
      match peek c with
      | None -> perr "unterminated string"
      | Some '\\' -> (
          advance c;
          match peek c with
          | Some (('"' | '\\') as ch) ->
              Buffer.add_char b ch;
              advance c;
              go ()
          | _ -> perr "invalid string escape")
      | Some '"' -> advance c
      | Some ch when ch < '\x20' || ch > '\x7e' -> perr "invalid string char"
      | Some ch ->
          Buffer.add_char b ch;
          advance c;
          go ()
    in
    go ();
    String (Buffer.contents b)

  let parse_token c =
    let start = c.i in
    advance c;
    while
      match peek c with
      | Some ch -> is_tchar ch || ch = ':' || ch = '/'
      | None -> false
    do
      advance c
    done;
    Token (String.sub c.s start (c.i - start))

  (* Padding may be missing (RFC 9651 §4.2.7), but it only goes at the end,
     and never takes more than two characters. *)
  let is_padded_right b64 =
    match String.index_opt b64 '=' with
    | None -> true
    | Some i ->
        let pad = String.length b64 - i in
        pad <= 2 && String.sub b64 i pad = String.make pad '='

  let parse_bytes c =
    advance c;
    let start = c.i in
    while match peek c with Some ch -> is_b64_char ch | None -> false do
      advance c
    done;
    if peek c <> Some ':' then perr "unterminated byte sequence";
    let b64 = String.sub c.s start (c.i - start) in
    advance c;
    if not (is_padded_right b64) then perr "invalid base64 in byte sequence";
    match Base64url.Base64url.decode_std b64 with
    | raw -> Bytes (if c.verbatim then b64 else raw)
    | exception _ -> perr "invalid base64 in byte sequence"

  let parse_boolean c =
    advance c;
    match peek c with
    | Some '1' ->
        advance c;
        Boolean true
    | Some '0' ->
        advance c;
        Boolean false
    | _ -> perr "invalid boolean"

  let parse_bare_item c =
    match peek c with
    | Some ('-' | '0' .. '9') -> parse_number c
    | Some '"' -> parse_string c
    | Some ':' -> parse_bytes c
    | Some '?' -> parse_boolean c
    | Some ch when is_alpha ch || ch = '*' -> parse_token c
    | Some '@' -> perr "dates are not supported"
    | Some '%' -> perr "display strings are not supported"
    | _ -> perr "expected bare item"

  let parse_params c : params =
    let ps = ref [] in
    while peek c = Some ';' do
      advance c;
      skip_sp c;
      let k = parse_key c in
      let v =
        if peek c = Some '=' then (
          advance c;
          parse_bare_item c)
        else Boolean true
      in
      ps := set k v !ps
    done;
    !ps

  let parse_item_at c : item =
    let v = parse_bare_item c in
    (v, parse_params c)

  let parse_inner_list c : inner_list =
    advance c;
    let items = ref [] in
    let rec go () =
      skip_sp c;
      match peek c with
      | Some ')' ->
          advance c;
          (List.rev !items, parse_params c)
      | None -> perr "unterminated inner list"
      | Some _ ->
          items := parse_item_at c :: !items;
          (match peek c with
          | Some (' ' | ')') -> ()
          | _ -> perr "expected space or ) in inner list");
          go ()
    in
    go ()

  let parse_member c =
    if peek c = Some '(' then Inner_list (parse_inner_list c)
    else Item (parse_item_at c)

  let finish c =
    skip_sp c;
    if not (eof c) then perr "trailing characters"

  let parse_dictionary_v ~verbatim (s : string) : dictionary =
    let c = { s; i = 0; verbatim } in
    skip_sp c;
    let d = ref [] in
    let rec go () =
      if not (eof c) then (
        let k = parse_key c in
        let m =
          if peek c = Some '=' then (
            advance c;
            parse_member c)
          else Item (Boolean true, parse_params c)
        in
        d := set k m !d;
        skip_ows c;
        if not (eof c) then (
          if peek c <> Some ',' then perr "expected , in dictionary";
          advance c;
          skip_ows c;
          if eof c then perr "trailing comma in dictionary";
          go ()))
    in
    go ();
    finish c;
    !d

  let parse_dictionary = parse_dictionary_v ~verbatim:false

  let reserialize_dictionary s =
    serialize_dictionary_v ~verbatim:true (parse_dictionary_v ~verbatim:true s)

  let parse_list (s : string) : member list =
    let c = { s; i = 0; verbatim = false } in
    skip_sp c;
    let xs = ref [] in
    let rec go () =
      if not (eof c) then (
        xs := parse_member c :: !xs;
        skip_ows c;
        if not (eof c) then (
          if peek c <> Some ',' then perr "expected , in list";
          advance c;
          skip_ows c;
          if eof c then perr "trailing comma in list";
          go ()))
    in
    go ();
    finish c;
    List.rev !xs

  let parse_item (s : string) : item =
    let c = { s; i = 0; verbatim = false } in
    skip_sp c;
    let it = parse_item_at c in
    finish c;
    it
end
