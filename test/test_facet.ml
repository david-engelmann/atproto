open OUnit2
open Atproto.Facet

let test_parse_mention _ =
  let json =
    `Assoc
      [
        ("index", `Assoc [ ("byteStart", `Int 0); ("byteEnd", `Int 5) ]);
        ( "features",
          `List
            [
              `Assoc
                [
                  ("$type", `String "app.bsky.richtext.facet#mention");
                  ("did", `String "did:plc:abc123xyz0001112223333");
                ];
            ] );
      ]
  in
  match Facet.parse_facet json with
  | `Mention m ->
      OUnit2.assert_equal 0 m.facet_index.byte_start;
      OUnit2.assert_equal
        ~printer:(fun x -> x)
        "did:plc:abc123xyz0001112223333" (List.hd m.features).did
  | _ -> OUnit2.assert_failure "expected mention"

let test_parse_link _ =
  let json =
    `Assoc
      [
        ("index", `Assoc [ ("byteStart", `Int 6); ("byteEnd", `Int 20) ]);
        ( "features",
          `List
            [
              `Assoc
                [
                  ("$type", `String "app.bsky.richtext.facet#link");
                  ("uri", `String "https://atproto.com");
                ];
            ] );
      ]
  in
  match Facet.parse_facet json with
  | `Link l ->
      OUnit2.assert_equal
        ~printer:(fun x -> x)
        "https://atproto.com" (List.hd l.features).uri
  | _ -> OUnit2.assert_failure "expected link"

let test_parse_tag _ =
  let json =
    `Assoc
      [
        ("index", `Assoc [ ("byteStart", `Int 21); ("byteEnd", `Int 29) ]);
        ( "features",
          `List
            [
              `Assoc
                [
                  ("$type", `String "app.bsky.richtext.facet#tag");
                  ("tag", `String "atproto");
                ];
            ] );
      ]
  in
  match Facet.parse_facet json with
  | `Tag t ->
      OUnit2.assert_equal
        ~printer:(fun x -> x)
        "atproto" (List.hd t.features).tag
  | _ -> OUnit2.assert_failure "expected tag"

let test_builders_and_serialize _ =
  let mention =
    Facet.mention ~byte_start:0 ~byte_end:5 "did:plc:abc123xyz0001112223333"
  in
  let link = Facet.link ~byte_start:6 ~byte_end:20 "https://atproto.com" in
  let tag = Facet.tag ~byte_start:21 ~byte_end:29 "atproto" in
  (match mention with
  | `Mention m ->
      OUnit2.assert_equal
        ~printer:(fun x -> x)
        "did:plc:abc123xyz0001112223333" (List.hd m.features).did
  | _ -> OUnit2.assert_failure "expected mention builder");
  let json = Facet.facets_to_json [ mention; link; tag ] in
  match json with
  | `List xs -> (
      OUnit2.assert_equal 3 (List.length xs);
      match Facet.parse_facet (List.hd xs) with
      | `Mention _ -> ()
      | _ -> OUnit2.assert_failure "roundtrip mention")
  | _ -> OUnit2.assert_failure "expected list"

(* Facet.detect, with cases from the Bluesky app's rich-text detection
   tests. Each facet renders as kind[start,end)=value. *)
let show text fs =
  List.map
    (fun f ->
      let a, b = Facet.byte_range f in
      let kind, value =
        match f with
        | `Mention m -> ("mention", (List.hd m.features).did)
        | `Link l -> ("link", (List.hd l.features).uri)
        | `Tag t -> ("tag", (List.hd t.features).tag)
      in
      Printf.sprintf "%s[%d,%d)=%s|%s" kind a b value
        (String.sub text a (b - a)))
    fs

let check ?resolve_handle text expected =
  assert_equal ~msg:text ~printer:(String.concat "; ") expected
    (show text (Facet.detect ?resolve_handle text))

let resolve h = if h = "nobody.test" then None else Some ("did:plc:" ^ h)

let test_detect_mentions _ =
  let check = check ~resolve_handle:resolve in
  check "no mention" [];
  check "@handle.com middle end"
    [ "mention[0,11)=did:plc:handle.com|@handle.com" ];
  check "start @handle.com end"
    [ "mention[6,17)=did:plc:handle.com|@handle.com" ];
  check "start middle @handle.com"
    [ "mention[13,24)=did:plc:handle.com|@handle.com" ];
  check "@full123-chars.test"
    [ "mention[0,19)=did:plc:full123-chars.test|@full123-chars.test" ];
  check "not@right" [];
  check "@handle.com!@#$chars"
    [ "mention[0,11)=did:plc:handle.com|@handle.com" ];
  check "@handle.com\n@handle.com"
    [
      "mention[0,11)=did:plc:handle.com|@handle.com";
      "mention[12,23)=did:plc:handle.com|@handle.com";
    ];
  check "parenthetical (@handle.com)"
    [ "mention[15,26)=did:plc:handle.com|@handle.com" ];
  check "end of sentence @handle.com."
    [ "mention[16,27)=did:plc:handle.com|@handle.com" ];
  check "@nobody.test is not found" [];
  (* An underscore after the handle characters means no handle, even
     after a trailing dot. *)
  check "@handle.com_x" [];
  check "@handle.com._" [];
  check "@nohandle" [];
  (* Without a resolver, mentions stay plain text. *)
  assert_equal [] (Facet.detect "@handle.com")

let test_detect_links _ =
  check "start https://middle.com end"
    [ "link[6,24)=https://middle.com|https://middle.com" ];
  check "start https://middle.com/foo/bar?baz=bux#hash end"
    [
      "link[6,45)=https://middle.com/foo/bar?baz=bux#hash|https://middle.com/foo/bar?baz=bux#hash";
    ];
  check "https://foo.com." [ "link[0,15)=https://foo.com|https://foo.com" ];
  check "https://foo.com, https://bar.com"
    [
      "link[0,15)=https://foo.com|https://foo.com";
      "link[17,32)=https://bar.com|https://bar.com";
    ];
  check "(https://foo.com)" [ "link[1,16)=https://foo.com|https://foo.com" ];
  check "https://en.wikipedia.org/wiki/Fish_(disambiguation)"
    [
      "link[0,51)=https://en.wikipedia.org/wiki/Fish_(disambiguation)|https://en.wikipedia.org/wiki/Fish_(disambiguation)";
    ];
  (* The app keeps only URIs that start with a lowercase "http". *)
  check "HTTP://foo.com" [];
  check "httpS://foo.com" [ "link[0,15)=httpS://foo.com|httpS://foo.com" ];
  check "nothttps://foo.com" [];
  check "https:// alone" [];
  check "example.com is not linked" []

let test_detect_tags _ =
  check "#a" [ "tag[0,2)=a|#a" ];
  check "#a #b" [ "tag[0,2)=a|#a"; "tag[3,5)=b|#b" ];
  check "#1" [];
  (* 64 UTF-16 code units at most: an emoji above U+FFFF counts 2. *)
  let smile = "\xF0\x9F\x98\x80" in
  let tag32 = String.concat "" (List.init 32 (fun _ -> smile)) in
  check ("#" ^ tag32) [ Printf.sprintf "tag[0,129)=%s|#%s" tag32 tag32 ];
  check ("#" ^ tag32 ^ smile) [];
  check
    ("#" ^ String.make 64 'a')
    [
      Printf.sprintf "tag[0,65)=%s|#%s" (String.make 64 'a')
        (String.make 64 'a');
    ];
  check ("#" ^ String.make 65 'a') [];
  check "#1a" [ "tag[0,3)=1a|#1a" ];
  check "#tag." [ "tag[0,4)=tag|#tag" ];
  check "body #thing, more" [ "tag[5,11)=thing|#thing" ];
  check "no#tag" [];
  check "#\xEF\xB8\x8F\xE2\x83\xA3" [];
  check "\xEF\xBC\x83full" [ "tag[0,7)=full|\xEF\xBC\x83full" ];
  check "#caf\xC3\xA9 ok" [ "tag[0,6)=caf\xC3\xA9|#caf\xC3\xA9" ];
  check
    ("#" ^ String.make 64 'a')
    [
      Printf.sprintf "tag[0,65)=%s|#%s" (String.make 64 'a')
        (String.make 64 'a');
    ];
  check ("#" ^ String.make 65 'a') []

let test_detect_mixed_utf8 _ =
  (* Byte offsets, not character offsets: the emoji is 4 bytes. *)
  let text = "\xF0\x9F\xA6\x8B hi @alice.test, see https://x.com #ocaml" in
  check ~resolve_handle:resolve text
    [
      "mention[8,19)=did:plc:alice.test|@alice.test";
      "link[25,38)=https://x.com|https://x.com";
      "tag[39,45)=ocaml|#ocaml";
    ];
  (* A no-break space separates tokens like a space. *)
  check "see\xC2\xA0https://x.com" [ "link[5,18)=https://x.com|https://x.com" ]

let suite =
  "facet"
  >::: [
         "test_parse_mention" >:: test_parse_mention;
         "test_detect_mentions" >:: test_detect_mentions;
         "test_detect_links" >:: test_detect_links;
         "test_detect_tags" >:: test_detect_tags;
         "test_detect_mixed_utf8" >:: test_detect_mixed_utf8;
         "test_parse_link" >:: test_parse_link;
         "test_parse_tag" >:: test_parse_tag;
         "test_builders_and_serialize" >:: test_builders_and_serialize;
       ]

let () = run_test_tt_main suite
