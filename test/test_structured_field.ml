open OUnit2
open Atproto.Structured_field

let pp x = x

let roundtrip_dict s =
  Structured_field.serialize_dictionary (Structured_field.parse_dictionary s)

(* RFC 9651 examples and the shapes RFC 9421 / atproto space MACs use. *)
let test_dictionary_roundtrip _ =
  List.iter
    (fun s -> assert_equal ~printer:pp s (roundtrip_dict s))
    [
      "en=\"Applepie\", da=:w4ZibGV0w6ZydGU=:";
      "a=?0, b, c;foo=bar";
      "rating=1.5, feelings=(joy sadness)";
      "a=(1 2), b=3, c=4;aa=bb, d=(5 6);valid";
      "mac=(\"atproto-space-commit\";sf);keyid=\"did:key:zDnaExample\";tag=\"atproto-space-commit\"";
      "ver=1, repo=\"did:example:alice\", \
       space=\"at:space/did:example:space/app.bsky.group/test\", \
       rev=\"3kbcq3p7ad400\", \
       data=:AQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQE=:";
    ]

let test_dictionary_normalizes _ =
  (* Whitespace and boolean-true values serialize canonically. *)
  assert_equal ~printer:pp "a=1, b, c=?0" (roundtrip_dict "a=1 ,   b=?1,c=?0");
  (* Duplicate keys overwrite in place (RFC 9651 4.2.2). *)
  assert_equal ~printer:pp "a=3, b=2" (roundtrip_dict "a=1, b=2, a=3");
  (* Unpadded byte sequences re-serialize padded. *)
  assert_equal ~printer:pp "x=:AQ==:" (roundtrip_dict "x=:AQ:")

(* What RFC 9421 [;sf] covers: canonical, but byte sequences as sent. *)
let test_reserialize_keeps_bytes _ =
  assert_equal ~printer:pp "a=:AQ:, b=1;x, c=?0"
    (Structured_field.reserialize_dictionary "a=:AQ:,   b=1;x=?1 , c=?0");
  assert_equal ~printer:pp "a=:AQ==:"
    (Structured_field.serialize_dictionary
       (Structured_field.parse_dictionary "a=:AQ:"));
  assert_raises (Structured_field.Parse_error "unterminated byte sequence")
    (fun () -> Structured_field.reserialize_dictionary "a=:AQ")

let test_values _ =
  match
    Structured_field.parse_dictionary
      "s=\"a\\\"b\\\\c\", t=foo/bar:baz, n=-42, d=0.25, y=:aGk=:"
  with
  | [
   ("s", Item (String "a\"b\\c", []));
   ("t", Item (Token "foo/bar:baz", []));
   ("n", Item (Integer -42, []));
   ("d", Item (Decimal 0.25, []));
   ("y", Item (Bytes "hi", []));
  ] ->
      ()
  | _ -> assert_failure "unexpected parse"

let test_inner_list_and_item _ =
  assert_equal ~printer:pp
    "(\"authorization\" \
     \"atproto-space-audience\");tag=\"atproto-space-credential\""
    (Structured_field.serialize_inner_list
       ( [ (String "authorization", []); (String "atproto-space-audience", []) ],
         [ ("tag", String "atproto-space-credential") ] ));
  assert_equal ~printer:pp "\"atproto-space-commit\";sf"
    (Structured_field.serialize_item
       (String "atproto-space-commit", [ ("sf", Boolean true) ]));
  assert_equal ~printer:pp "1.5"
    (Structured_field.serialize_bare_item (Decimal 1.5));
  match Structured_field.parse_list "(\"a\" \"b\");x, c" with
  | [
   Inner_list ([ (String "a", []); (String "b", []) ], [ ("x", Boolean true) ]);
   Item (Token "c", []);
  ] ->
      ()
  | _ -> assert_failure "unexpected list"

let test_rejects _ =
  List.iter
    (fun s ->
      assert_bool s
        (match Structured_field.parse_dictionary s with
        | _ -> false
        | exception Structured_field.Parse_error _ -> true))
    [
      "a=1,";
      "A=1";
      "a=\"unterminated";
      "a=\"bad\\escape\"";
      "a=(1 2";
      "a=1 b=2";
      "a=?2";
      "a=1234567890123456";
      "a=1.2345";
      "a=@1659578233";
      (* Padding in the wrong place, or too much of it. *)
      "a=:AQ===:";
      "a=:=AQ==:";
      "a=:A=Q=:";
    ]

let suite =
  "structured_field"
  >::: [
         "test_dictionary_roundtrip" >:: test_dictionary_roundtrip;
         "test_dictionary_normalizes" >:: test_dictionary_normalizes;
         "test_reserialize_keeps_bytes" >:: test_reserialize_keeps_bytes;
         "test_values" >:: test_values;
         "test_inner_list_and_item" >:: test_inner_list_and_item;
         "test_rejects" >:: test_rejects;
       ]

let () = run_test_tt_main suite
