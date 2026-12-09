open Dag_cbor

(** STAR archives ({{:https://dasl.ing/star.html}dasl.ing/star},
    media type [application/vnd.dasl.star]): a DRISL metadata map with a
    string [$type], then ordered key/value byte pairs.

    {[
      [ 2a 6c 01 00 | len | meta ] [ 01 | len | key | len | val ] ... [ 00 ]
    ]}

    Each [len] is an unsigned varint in its shortest form (at most 9
    bytes). The metadata must be canonical DRISL (re-encodes to the same
    bytes, no duplicate keys). Applications define what keys and values
    mean in a profile named by the metadata [$type]; atproto space repos
    use [atproto-space-repo] and space meta archives
    [atproto-space-meta] (see [Space_sync]).

    Checked against the microcosm.blue/star interop fixtures that
    bluesky-social/atproto vendors. *)
module Star : sig
  exception Parse_error of string

  type pair = { key : string; value : string }

  type limits = {
    max_meta_length : int option;
    max_key_length : int option;
    max_value_length : int option;
  }

  val no_limits : limits
  val magic : string

  val write : meta:Dag_cbor.value -> pair list -> string
  (** Serialize an archive. [meta] must be a map with a string [$type]
      (raises [Invalid_argument] otherwise). Pairs keep their order. *)

  type t = { meta : Dag_cbor.value; meta_type : string; pairs : pair list }

  val read : ?limits:limits -> string -> t
  (** Parse a whole archive. Raises [Parse_error] on bad magic, a
      non-canonical or oversized varint, non-canonical or [$type]-less
      metadata, a length over [limits], truncation, an invalid control
      byte, or bytes after the terminator. *)

  val fold :
    ?limits:limits ->
    ?on_meta:(Dag_cbor.value -> unit) ->
    string ->
    init:'a ->
    f:('a -> pair -> 'a) ->
    Dag_cbor.value * 'a
  (** Like {!read}, folding over pairs instead of collecting them.
      [on_meta] sees the metadata before any pair is read (to reject an
      archive early). *)

  val encode_varint : int -> string
end = struct
  exception Parse_error of string

  type pair = { key : string; value : string }

  type limits = {
    max_meta_length : int option;
    max_key_length : int option;
    max_value_length : int option;
  }

  let no_limits =
    { max_meta_length = None; max_key_length = None; max_value_length = None }

  let magic = "\x2a\x6c\x01\x00"
  let control_pair = '\x01'
  let control_end = '\x00'
  let max_varint_bytes = 9
  let fail msg = raise (Parse_error msg)

  let encode_varint n =
    if n < 0 then invalid_arg "Star.encode_varint: negative";
    let b = Buffer.create 4 in
    let rec go n =
      if n >= 0x80 then (
        Buffer.add_char b (Char.chr (n land 0x7f lor 0x80));
        go (n lsr 7))
      else Buffer.add_char b (Char.chr n)
    in
    go n;
    Buffer.contents b

  let meta_type_of = function
    | Dag_cbor.Map fields -> (
        match List.assoc_opt "$type" fields with
        | Some (Dag_cbor.Text t) -> Some t
        | _ -> None)
    | _ -> None

  let write ~meta pairs =
    if meta_type_of meta = None then
      invalid_arg "Star.write: metadata must be a map with a string $type";
    let b = Buffer.create 256 in
    let frame s =
      Buffer.add_string b (encode_varint (String.length s));
      Buffer.add_string b s
    in
    Buffer.add_string b magic;
    frame (Dag_cbor.encode meta);
    List.iter
      (fun { key; value } ->
        Buffer.add_char b control_pair;
        frame key;
        frame value)
      pairs;
    Buffer.add_char b control_end;
    Buffer.contents b

  type t = { meta : Dag_cbor.value; meta_type : string; pairs : pair list }
  type cursor = { s : string; mutable i : int }

  let read_byte c =
    if c.i >= String.length c.s then fail "unexpected end of archive";
    let ch = c.s.[c.i] in
    c.i <- c.i + 1;
    Char.code ch

  let read_varint c =
    let rec go i value =
      if i >= max_varint_bytes then fail "varint too long"
      else
        let byte = read_byte c in
        let value = value + ((byte land 0x7f) lsl (7 * i)) in
        if byte < 0x80 then (
          if byte = 0 && i > 0 then fail "non-canonical varint";
          value)
        else go (i + 1) value
    in
    go 0 0

  let read_frame c limit what =
    let len = read_varint c in
    (match limit with
    | Some max when len > max ->
        fail (Printf.sprintf "%s length %d exceeds limit of %d" what len max)
    | _ -> ());
    if len < 0 || len > String.length c.s - c.i then
      fail "unexpected end of archive";
    let s = String.sub c.s c.i len in
    c.i <- c.i + len;
    s

  let rec has_duplicate_keys = function
    | Dag_cbor.Map fields ->
        let keys = List.map fst fields in
        List.length (List.sort_uniq String.compare keys) <> List.length keys
        || List.exists (fun (_, v) -> has_duplicate_keys v) fields
    | Dag_cbor.Array xs -> List.exists has_duplicate_keys xs
    | Dag_cbor.Tag (_, v) -> has_duplicate_keys v
    | _ -> false

  let parse_meta bytes =
    let meta =
      try Dag_cbor.decode bytes
      with Dag_cbor.Decode_error msg | Failure msg ->
        fail ("invalid metadata: " ^ msg)
    in
    let meta_type =
      match meta_type_of meta with
      | Some t -> t
      | None -> fail "metadata must be a map with a $type"
    in
    if has_duplicate_keys meta then fail "metadata has duplicate map keys";
    if Dag_cbor.encode meta <> bytes then fail "metadata is not canonical DRISL";
    (meta, meta_type)

  let fold ?(limits = no_limits) ?(on_meta = ignore) s ~init ~f =
    let c = { s; i = 0 } in
    if String.length s < 4 || String.sub s 0 4 <> magic then
      fail "invalid magic bytes";
    c.i <- 4;
    let meta, _ = parse_meta (read_frame c limits.max_meta_length "meta") in
    on_meta meta;
    let rec loop acc =
      match Char.chr (read_byte c) with
      | ch when ch = control_end ->
          if c.i <> String.length s then
            fail "unexpected bytes after end of archive";
          acc
      | ch when ch = control_pair ->
          let key = read_frame c limits.max_key_length "key" in
          let value = read_frame c limits.max_value_length "value" in
          loop (f acc { key; value })
      | ch -> fail (Printf.sprintf "invalid control byte: %d" (Char.code ch))
    in
    (meta, loop init)

  let read ?limits s =
    let meta, rev_pairs = fold ?limits s ~init:[] ~f:(fun acc p -> p :: acc) in
    let meta_type = Option.get (meta_type_of meta) in
    { meta; meta_type; pairs = List.rev rev_pairs }
end
