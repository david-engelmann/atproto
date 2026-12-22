open OUnit2
open Atproto.Records
open Atproto.Facet
open Atproto.Embed

let test_post_builder _ =
  let facets = [ Facet.tag ~byte_start:0 ~byte_end:8 "atproto" ] in
  let embed =
    Embed.parse_embed
      (`Assoc
        [
          ("$type", `String "app.bsky.embed.record");
          ( "record",
            `Assoc
              [
                ( "uri",
                  `String "at://did:plc:alice/app.bsky.feed.post/3jzfcijpj2z2a"
                );
                ("cid", `String "bafyreihdummy000000000000000000000000000000000");
              ] );
        ])
  in
  let json =
    Records.post ~text:"#atproto quote" ~created_at:"2024-01-01T00:00:00.000Z"
      ~langs:[ "en" ] ~facets ~embed ~tags:[ "dev" ] ~topic:"Type systems"
      ~self_labels:[ "graphic-media" ] ()
  in
  let open Yojson.Safe.Util in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "app.bsky.feed.post"
    (json |> member "$type" |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "app.bsky.embed.record"
    (json |> member "embed" |> member "$type" |> to_string);
  OUnit2.assert_equal
    (`Assoc [ ("value", `String "Type systems") ])
    (json |> member "topic");
  OUnit2.assert_equal (Some "Type systems")
    (Atproto.Feed.Feed.parse_post_record json).topic;
  OUnit2.assert_equal (Some "Type systems")
    (Atproto.Repo.Repo.parse_post_record json).topic;
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "graphic-media"
    (json |> member "labels" |> member "values" |> to_list |> List.hd
   |> member "val" |> to_string)

let test_graph_and_like_builders _ =
  let like =
    Records.like ~uri:"at://did:plc:alice/app.bsky.feed.post/3jzfcijpj2z2a"
      ~cid:"bafyreihdummy000000000000000000000000000000000"
      ~created_at:"2024-01-01T00:00:00.000Z" ()
  in
  let follow =
    Records.follow ~subject:"did:plc:alice000111222333444555666"
      ~created_at:"2024-01-01T00:00:00.000Z" ()
  in
  let block =
    Records.block ~subject:"did:plc:bob000111222333444555666777"
      ~created_at:"2024-01-01T00:00:00.000Z" ()
  in
  let profile =
    Records.profile ~display_name:"Ada" ~pronouns:"she/her"
      ~website:"https://atproto.com"
      ~joined_via_starter_pack:
        (`Assoc
          [
            ( "uri",
              `String
                "at://did:plc:alice000111222333444555666/app.bsky.graph.starterpack/3k"
            );
            ("cid", `String "bafyreipack");
          ])
      ()
  in
  let open Yojson.Safe.Util in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "app.bsky.feed.like"
    (like |> member "$type" |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "did:plc:alice000111222333444555666"
    (follow |> member "subject" |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "app.bsky.graph.block"
    (block |> member "$type" |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "Ada"
    (profile |> member "displayName" |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "at://did:plc:alice000111222333444555666/app.bsky.graph.starterpack/3k"
    (profile |> member "joinedViaStarterPack" |> member "uri" |> to_string)

let test_list_and_starterpack_builders _ =
  let list =
    Records.list ~name:"Friends" ~purpose:Records.purpose_curatelist
      ~created_at:"2024-01-01T00:00:00.000Z" ~description:"pals"
      ~self_labels:[ "graphic-media" ] ()
  in
  let item =
    Records.listitem ~subject:"did:plc:alice000111222333444555666"
      ~list:"at://did:plc:alice000111222333444555666/app.bsky.graph.list/3k"
      ~created_at:"2024-01-01T00:00:00.000Z" ()
  in
  let pack =
    Records.starterpack ~name:"Start here"
      ~list:"at://did:plc:alice000111222333444555666/app.bsky.graph.list/3k"
      ~created_at:"2024-01-01T00:00:00.000Z"
      ~feeds:
        [
          "at://did:plc:z72i7hdynmk6r22z27h6tvur/app.bsky.feed.generator/whats-hot";
        ]
      ()
  in
  let open Yojson.Safe.Util in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "app.bsky.graph.list"
    (list |> member "$type" |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "app.bsky.graph.defs#curatelist"
    (list |> member "purpose" |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "app.bsky.graph.listitem"
    (item |> member "$type" |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "app.bsky.graph.starterpack"
    (pack |> member "$type" |> to_string);
  OUnit2.assert_equal 1 (pack |> member "feeds" |> to_list |> List.length);
  let optout =
    Records.referencelistoptout
      ~subject:"at://did:plc:alice000111222333444555666/app.bsky.graph.list/3k"
      ~created_at:"2024-01-01T00:00:00.000Z" ()
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "app.bsky.graph.referencelistoptout"
    (optout |> member "$type" |> to_string);
  let parsed_optout = Records.parse_referencelistoptout optout in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "at://did:plc:alice000111222333444555666/app.bsky.graph.list/3k"
    parsed_optout.subject;
  let parsed_list = Records.parse_list list in
  OUnit2.assert_equal ~printer:(fun x -> x) "Friends" parsed_list.name;
  let parsed_item = Records.parse_listitem item in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "did:plc:alice000111222333444555666" parsed_item.subject;
  let parsed_pack = Records.parse_starterpack pack in
  OUnit2.assert_equal ~printer:(fun x -> x) "Start here" parsed_pack.name;
  OUnit2.assert_equal 1 (List.length parsed_pack.feeds);
  let decl =
    Records.chat_declaration ~allow_incoming:"following"
      ~allow_group_invites:"none" ()
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "chat.bsky.actor.declaration"
    (decl |> member "$type" |> to_string);
  let parsed = Records.parse_chat_declaration decl in
  OUnit2.assert_equal ~printer:(fun x -> x) "following" parsed.allow_incoming;
  OUnit2.assert_equal (Some "none") parsed.allow_group_invites

let test_parse_like_and_follow _ =
  let like =
    Records.parse_like
      (`Assoc
        [
          ("$type", `String "app.bsky.feed.like");
          ( "subject",
            `Assoc
              [
                ( "uri",
                  `String "at://did:plc:alice/app.bsky.feed.post/3jzfcijpj2z2a"
                );
                ("cid", `String "bafyreihdummy000000000000000000000000000000000");
              ] );
          ("createdAt", `String "2024-01-01T00:00:00.000Z");
        ])
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "at://did:plc:alice/app.bsky.feed.post/3jzfcijpj2z2a" like.subject.uri;
  let follow =
    Records.parse_follow
      (`Assoc
        [
          ("subject", `String "did:plc:alice000111222333444555666");
          ("createdAt", `String "2024-01-01T00:00:00.000Z");
        ])
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "did:plc:alice000111222333444555666" follow.subject

let test_remaining_record_builders _ =
  let open Yojson.Safe.Util in
  let status =
    Records.status ~status:Records.status_live
      ~created_at:"2024-01-01T00:00:00.000Z" ~duration_minutes:30 ()
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "app.bsky.actor.status"
    (status |> member "$type" |> to_string);
  OUnit2.assert_equal 30 (status |> member "durationMinutes" |> to_int);
  let parsed_status = Records.parse_status status in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    Records.status_live parsed_status.status;
  let vis =
    Records.content_visibility_declaration
      ~hide_from_algorithmic_recommendations:true ()
  in
  OUnit2.assert_equal true
    (vis |> member "hideFromAlgorithmicRecommendations" |> to_bool);
  let ver =
    Records.verification ~subject:"did:plc:alice000111222333444555666"
      ~handle:"alice.test" ~display_name:"Alice"
      ~created_at:"2024-01-01T00:00:00.000Z" ()
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "app.bsky.graph.verification"
    (ver |> member "$type" |> to_string);
  let gate =
    Records.threadgate
      ~post:"at://did:plc:alice/app.bsky.feed.post/3jzfcijpj2z2a"
      ~created_at:"2024-01-01T00:00:00.000Z"
      ~allow:[ `Mention; `List "at://did:plc:alice/app.bsky.graph.list/3k" ]
      ~hidden_replies:[ "at://did:plc:alice/app.bsky.feed.post/hidden" ]
      ()
  in
  let parsed_gate = Records.parse_threadgate gate in
  OUnit2.assert_equal 1 (List.length parsed_gate.hidden_replies);
  (match parsed_gate.allow with
  | Some [ `Mention; `List _ ] -> ()
  | _ -> OUnit2.assert_failure "expected mention + list rules");
  let postgate =
    Records.postgate ~post:"at://did:plc:alice/app.bsky.feed.post/3jzfcijpj2z2a"
      ~created_at:"2024-01-01T00:00:00.000Z" ~embedding_rules:[ `Disable ] ()
  in
  let parsed_pg = Records.parse_postgate postgate in
  OUnit2.assert_equal [ `Disable ] parsed_pg.embedding_rules;
  let gen =
    Records.generator ~did:"did:plc:feed000111222333444555666777"
      ~display_name:"Hot" ~created_at:"2024-01-01T00:00:00.000Z"
      ~accepts_interactions:true ()
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "app.bsky.feed.generator"
    (gen |> member "$type" |> to_string);
  let decl =
    Records.notification_declaration ~allow_subscriptions:"mutuals" ()
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "mutuals" (Records.parse_notification_declaration decl).allow_subscriptions;
  let labeler =
    Records.labeler_service
      ~policies:(`Assoc [ ("labelValues", `List [ `String "!hide" ]) ])
      ~created_at:"2024-01-01T00:00:00.000Z"
      ~reason_types:[ "com.atproto.moderation.defs#reasonSpam" ]
      ()
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "app.bsky.labeler.service"
    (labeler |> member "$type" |> to_string);
  let schema =
    Records.lexicon_schema ~id:"com.example.ping"
      ~description:"tiny ping lexicon"
      ~defs:
        (`Assoc
          [
            ( "main",
              `Assoc
                [
                  ("type", `String "query");
                  ("parameters", `Assoc [ ("type", `String "params") ]);
                ] );
          ])
      ()
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "com.atproto.lexicon.schema"
    (schema |> member "$type" |> to_string);
  OUnit2.assert_equal 1 (schema |> member "lexicon" |> to_int);
  let parsed = Records.parse_lexicon_schema schema in
  OUnit2.assert_equal 1 parsed.lexicon;
  OUnit2.assert_equal (Some "com.example.ping") parsed.id

let test_link_record _ =
  let open Yojson.Safe.Util in
  let icon =
    `Assoc
      [
        ("$type", `String "blob");
        ("ref", `Assoc [ ("$link", `String "bafkreiicon") ]);
        ("mimeType", `String "image/png");
        ("size", `Int 1234);
      ]
  in
  let link =
    Records.link ~url:"https://alice.example/blog"
      ~created_at:"2026-01-01T00:00:00.000Z" ~title:"Blog" ~icon
      ~self_labels:[ "graphic-media" ] ()
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "app.bsky.actor.link"
    (link |> member "$type" |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    Records.nsid_link
    (link |> member "$type" |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "https://alice.example/blog"
    (link |> member "url" |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "2026-01-01T00:00:00.000Z"
    (link |> member "createdAt" |> to_string);
  OUnit2.assert_equal icon (link |> member "icon");
  let parsed = Records.parse_link link in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "https://alice.example/blog" parsed.url;
  OUnit2.assert_equal (Some "Blog") parsed.title;
  OUnit2.assert_equal (Some icon) parsed.icon;
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "2026-01-01T00:00:00.000Z" parsed.created_at;
  OUnit2.assert_equal (Some [ "graphic-media" ]) parsed.self_labels;
  let minimal =
    Records.link ~url:"https://alice.example/"
      ~created_at:"2026-01-01T00:00:00.000Z" ()
  in
  OUnit2.assert_equal `Null (minimal |> member "title");
  OUnit2.assert_equal `Null (minimal |> member "icon");
  OUnit2.assert_equal `Null (minimal |> member "labels");
  let parsed_min = Records.parse_link minimal in
  OUnit2.assert_equal None parsed_min.title;
  OUnit2.assert_equal None parsed_min.icon;
  OUnit2.assert_equal None parsed_min.self_labels

let test_profile_links _ =
  let open Yojson.Safe.Util in
  let did = "did:plc:alice000111222333444555666" in
  let link_a = "at://" ^ did ^ "/app.bsky.actor.link/3la" in
  let link_b = "at://" ^ did ^ "/app.bsky.actor.link/3lb" in
  let profile =
    Records.profile ~display_name:"Ada" ~website:"https://atproto.com"
      ~links:
        [
          Records.strong_ref ~uri:link_a ~cid:"bafyreia";
          Records.strong_ref ~uri:link_b ~cid:"bafyreib";
        ]
      ~created_at:"2026-01-01T00:00:00.000Z" ()
  in
  OUnit2.assert_equal [ link_a; link_b ]
    (profile |> member "links" |> to_list
    |> List.map (fun r -> r |> member "uri" |> to_string));
  let parsed = Records.parse_profile profile in
  OUnit2.assert_equal (Some "Ada") parsed.display_name;
  OUnit2.assert_equal (Some "https://atproto.com") parsed.website;
  OUnit2.assert_equal (Some "2026-01-01T00:00:00.000Z") parsed.created_at;
  (match parsed.links with
  | Some [ a; b ] ->
      OUnit2.assert_equal ~printer:(fun x -> x) link_a a.uri;
      OUnit2.assert_equal ~printer:(fun x -> x) "bafyreia" a.cid;
      OUnit2.assert_equal ~printer:(fun x -> x) link_b b.uri
  | _ -> OUnit2.assert_failure "expected two profile links in order");
  let old =
    Records.parse_profile
      (`Assoc
        [
          ("$type", `String "app.bsky.actor.profile");
          ("displayName", `String "Old");
          ("description", `String "before links");
          ( "avatar",
            `Assoc
              [
                ("$type", `String "blob");
                ("ref", `Assoc [ ("$link", `String "bafkreiavatar") ]);
                ("mimeType", `String "image/jpeg");
                ("size", `Int 99);
              ] );
          ( "pinnedPost",
            `Assoc
              [
                ( "uri",
                  `String ("at://" ^ did ^ "/app.bsky.feed.post/3jzfcijpj2z2a")
                );
                ("cid", `String "bafyreipost");
              ] );
          ( "labels",
            `Assoc
              [
                ("$type", `String "com.atproto.label.defs#selfLabels");
                ( "values",
                  `List [ `Assoc [ ("val", `String "!no-unauthenticated") ] ] );
              ] );
        ])
  in
  OUnit2.assert_equal None old.links;
  OUnit2.assert_equal None old.website;
  OUnit2.assert_equal (Some "before links") old.description;
  OUnit2.assert_bool "avatar blob kept" (old.avatar <> None);
  OUnit2.assert_equal (Some [ "!no-unauthenticated" ]) old.self_labels;
  (match old.pinned_post with
  | Some r -> OUnit2.assert_equal ~printer:(fun x -> x) "bafyreipost" r.cid
  | None -> OUnit2.assert_failure "expected pinnedPost");
  OUnit2.assert_equal None old.joined_via_starter_pack;
  let no_links = Records.profile ~display_name:"Ada" () in
  OUnit2.assert_equal `Null (no_links |> member "links")

let suite =
  "records"
  >::: [
         "test_post_builder" >:: test_post_builder;
         "test_graph_and_like_builders" >:: test_graph_and_like_builders;
         "test_list_and_starterpack_builders"
         >:: test_list_and_starterpack_builders;
         "test_parse_like_and_follow" >:: test_parse_like_and_follow;
         "test_remaining_record_builders" >:: test_remaining_record_builders;
         "test_link_record" >:: test_link_record;
         "test_profile_links" >:: test_profile_links;
       ]

let () = run_test_tt_main suite
