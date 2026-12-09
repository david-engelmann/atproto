open OUnit2
open Atproto.Star
open Atproto.Hash
open Atproto.Dag_cbor

(* microcosm.blue/star interop fixtures, as vendored by
   bluesky-social/atproto packages/star/tests/interop (see
   fixtures/star/README.md). *)

let load name =
  Yojson.Safe.from_file (Filename.concat "fixtures/star" name)
  |> Yojson.Safe.Util.to_list

let hex_decode h = Hash.hex_decode (String.lowercase_ascii h)
let str j k = Yojson.Safe.Util.(to_string (member k j))

let test_valid _ =
  let fixtures = load "valid-star-fixtures.json" in
  assert_equal ~printer:string_of_int 19 (List.length fixtures);
  List.iter
    (fun fx ->
      let comment = str fx "comment" in
      let star = hex_decode (str fx "star_hex") in
      let decoded = Yojson.Safe.Util.member "decoded" fx in
      let meta = Dag_cbor.of_yojson (Yojson.Safe.Util.member "meta" decoded) in
      let pairs =
        Yojson.Safe.Util.(member "pairs" decoded |> to_list)
        |> List.map (fun p ->
               {
                 Star.key = hex_decode (str p "key_hex");
                 value = hex_decode (str p "value_hex");
               })
      in
      let got =
        try Star.read star
        with Star.Parse_error msg -> assert_failure (comment ^ ": " ^ msg)
      in
      assert_equal ~msg:(comment ^ ": meta") (Dag_cbor.encode meta)
        (Dag_cbor.encode got.meta);
      assert_equal ~msg:(comment ^ ": pairs") pairs got.pairs;
      assert_equal ~msg:(comment ^ ": write") ~printer:Hash.hex_encode star
        (Star.write ~meta pairs))
    fixtures

let test_invalid _ =
  let fixtures = load "invalid-star-fixtures.json" in
  assert_equal ~printer:string_of_int 37 (List.length fixtures);
  List.iter
    (fun fx ->
      let comment = str fx "comment" in
      let star = hex_decode (str fx "star_hex") in
      match Star.read star with
      | _ -> assert_failure ("accepted invalid archive: " ^ comment)
      | exception Star.Parse_error _ -> ())
    fixtures

let test_limits _ =
  let star =
    Star.write
      ~meta:(Dag_cbor.Map [ ("$type", Dag_cbor.Text "t") ])
      [ { Star.key = "k"; value = String.make 10 'v' } ]
  in
  let limits = { Star.no_limits with max_value_length = Some 9 } in
  assert_raises (Star.Parse_error "value length 10 exceeds limit of 9")
    (fun () -> Star.read ~limits star);
  assert_equal 1 (List.length (Star.read star).pairs)

let test_varint _ =
  assert_equal ~printer:Hash.hex_encode "\x7f" (Star.encode_varint 127);
  assert_equal ~printer:Hash.hex_encode "\x80\x01" (Star.encode_varint 128);
  assert_equal ~printer:Hash.hex_encode "\xac\x02" (Star.encode_varint 300)

let suite =
  "star"
  >::: [
         "test_valid" >:: test_valid;
         "test_invalid" >:: test_invalid;
         "test_limits" >:: test_limits;
         "test_varint" >:: test_varint;
       ]

let () = run_test_tt_main suite
