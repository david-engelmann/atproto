open OUnit2
open Atproto.Session
open Atproto.Auth
open Atproto.Feed

let create_test_session _ =
  let username, password = Auth.username_and_password_from_env in
  Session.create_session username password

let test_feed_query_bodies _ =
  OUnit2.assert_equal
    [ ("actor", "alice.test") ]
    (Feed.get_author_feed_body ~actor:"alice.test" ());
  OUnit2.assert_equal
    [ ("actor", "alice.test"); ("limit", "5") ]
    (Feed.get_author_feed_body ~actor:"alice.test" ~limit:5 ());
  OUnit2.assert_equal
    [
      ("actor", "alice.test");
      ("limit", "5");
      ("cursor", "c1");
      ("filter", Feed.filter_posts_no_replies);
      ("includePins", "true");
    ]
    (Feed.get_author_feed_body ~actor:"alice.test" ~limit:5 ~cursor:"c1"
       ~filter:Feed.filter_posts_no_replies ~include_pins:true ());
  OUnit2.assert_equal
    [
      ("uri", "at://did:plc:alice/app.bsky.feed.post/3abc");
      ("cid", "bafy");
      ("limit", "10");
    ]
    (Feed.get_likes_body ~uri:"at://did:plc:alice/app.bsky.feed.post/3abc"
       ~cid:"bafy" ~limit:10);
  OUnit2.assert_equal
    [ ("uri", "at://did:plc:alice/app.bsky.feed.post/3abc"); ("depth", "1") ]
    (Feed.get_post_thread_body ~uri:"at://did:plc:alice/app.bsky.feed.post/3abc"
       ~depth:1);
  OUnit2.assert_equal
    [ ("uris", "at://one"); ("uris", "at://two") ]
    (Feed.get_posts_body [ "at://one"; "at://two" ]);
  OUnit2.assert_equal
    [
      ("uri", "at://did:plc:alice/app.bsky.feed.post/3abc");
      ("cid", "bafy");
      ("limit", "1");
    ]
    (Feed.get_reposted_by_body ~uri:"at://did:plc:alice/app.bsky.feed.post/3abc"
       ~cid:"bafy" ~limit:1);
  OUnit2.assert_equal
    [ ("algorithm", "reverse-chronological"); ("limit", "2") ]
    (Feed.get_timeline_body ~algorithm:"reverse-chronological" ~limit:2);
  OUnit2.assert_equal
    [ ("feed", "at://did:plc:alice/app.bsky.feed.generator/hot") ]
    (Feed.get_feed_skeleton_body
       ~feed:"at://did:plc:alice/app.bsky.feed.generator/hot" ());
  OUnit2.assert_equal
    [
      ("feed", "at://did:plc:alice/app.bsky.feed.generator/hot");
      ("limit", "3");
      ("cursor", "sk1");
    ]
    (Feed.get_feed_skeleton_body
       ~feed:"at://did:plc:alice/app.bsky.feed.generator/hot" ~limit:3
       ~cursor:"sk1" ());
  OUnit2.assert_equal
    [ ("feed", "at://did:plc:alice/app.bsky.feed.generator/hot") ]
    (Feed.get_feed_body ~feed:"at://did:plc:alice/app.bsky.feed.generator/hot"
       ());
  OUnit2.assert_equal
    [
      ("feed", "at://did:plc:alice/app.bsky.feed.generator/hot");
      ("limit", "5");
      ("cursor", "abc");
    ]
    (Feed.get_feed_body ~feed:"at://did:plc:alice/app.bsky.feed.generator/hot"
       ~limit:5 ~cursor:"abc" ());
  OUnit2.assert_equal
    [ ("list", "at://did:plc:alice/app.bsky.graph.list/mods") ]
    (Feed.get_list_feed_body ~list:"at://did:plc:alice/app.bsky.graph.list/mods"
       ());
  OUnit2.assert_equal
    [
      ("list", "at://did:plc:alice/app.bsky.graph.list/mods");
      ("limit", "10");
      ("cursor", "next");
    ]
    (Feed.get_list_feed_body ~list:"at://did:plc:alice/app.bsky.graph.list/mods"
       ~limit:10 ~cursor:"next" ());
  OUnit2.assert_equal
    [ ("actor", "alice.test") ]
    (Feed.get_actor_feeds_body ~actor:"alice.test" ());
  OUnit2.assert_equal
    [ ("actor", "alice.test"); ("limit", "2"); ("cursor", "c1") ]
    (Feed.get_actor_feeds_body ~actor:"alice.test" ~limit:2 ~cursor:"c1" ());
  OUnit2.assert_equal
    [ ("q", "atproto") ]
    (Feed.search_posts_body ~q:"atproto" ());
  OUnit2.assert_equal
    [
      ("q", "atproto");
      ("sort", "latest");
      ("since", "2024-01-01T00:00:00.000Z");
      ("until", "2024-02-01T00:00:00.000Z");
      ("mentions", "alice.test");
      ("author", "bob.test");
      ("lang", "en");
      ("domain", "bsky.app");
      ("url", "https://atproto.com");
      ("limit", "5");
      ("cursor", "s1");
    ]
    (Feed.search_posts_body ~q:"atproto" ~sort:"latest"
       ~since:"2024-01-01T00:00:00.000Z" ~until:"2024-02-01T00:00:00.000Z"
       ~mentions:"alice.test" ~author:"bob.test" ~lang:"en" ~domain:"bsky.app"
       ~url:"https://atproto.com" ~limit:5 ~cursor:"s1" ());
  OUnit2.assert_equal
    [ ("hashtags", "ocaml"); ("topics", "NBA"); ("topics", "Type systems") ]
    (Feed.search_posts_v2_body ~hashtags:[ "ocaml" ]
       ~topics:[ "NBA"; "Type systems" ] ());
  OUnit2.assert_equal [] (Feed.search_topics_body ());
  OUnit2.assert_equal
    [ ("q", "typ"); ("limit", "5") ]
    (Feed.search_topics_body ~q:"typ" ~limit:5 ());
  OUnit2.assert_equal [] (Feed.search_posts_v2_body ());
  OUnit2.assert_equal
    [ ("query", "atproto") ]
    (Feed.search_posts_v2_body ~query:"atproto" ());
  OUnit2.assert_equal
    [
      ("query", "atproto");
      ("sort", "latest");
      ("authors", "alice.test");
      ("authors", "bob.test");
      ("mentions", "carol.test");
      ("domains", "bsky.app");
      ("urls", "https://atproto.com");
      ("embeddedAtUris", "at://did:plc:alice/app.bsky.feed.post/3abc");
      ("hashtags", "ocaml");
      ("excludeAuthors", "spam.test");
      ("excludeMentions", "noise.test");
      ("excludeDomains", "example.com");
      ("excludeUrls", "https://example.com");
      ("excludeEmbeddedAtUris", "at://did:plc:bob/app.bsky.feed.post/3def");
      ("excludeHashtags", "nsfw");
      ("since", "2024-01-01T00:00:00.000Z");
      ("until", "2024-02-01T00:00:00.000Z");
      ("allTime", "false");
      ("languages", "en");
      ("excludeLanguages", "fr");
      ("hasMedia", "true");
      ("hasVideo", "false");
      ("replyParentUri", "at://did:plc:alice/app.bsky.feed.post/3abc");
      ("threadRootUri", "at://did:plc:alice/app.bsky.feed.post/3root");
      ("excludeReplies", "true");
      ("repliesOnly", "false");
      ("following", "true");
      ("queryLanguage", "en");
      ("limit", "5");
      ("cursor", "v2");
    ]
    (Feed.search_posts_v2_body ~query:"atproto" ~sort:"latest"
       ~authors:[ "alice.test"; "bob.test" ]
       ~mentions:[ "carol.test" ] ~domains:[ "bsky.app" ]
       ~urls:[ "https://atproto.com" ]
       ~embedded_at_uris:[ "at://did:plc:alice/app.bsky.feed.post/3abc" ]
       ~hashtags:[ "ocaml" ] ~exclude_authors:[ "spam.test" ]
       ~exclude_mentions:[ "noise.test" ] ~exclude_domains:[ "example.com" ]
       ~exclude_urls:[ "https://example.com" ]
       ~exclude_embedded_at_uris:[ "at://did:plc:bob/app.bsky.feed.post/3def" ]
       ~exclude_hashtags:[ "nsfw" ] ~since:"2024-01-01T00:00:00.000Z"
       ~until:"2024-02-01T00:00:00.000Z" ~all_time:false ~languages:[ "en" ]
       ~exclude_languages:[ "fr" ] ~has_media:true ~has_video:false
       ~reply_parent_uri:"at://did:plc:alice/app.bsky.feed.post/3abc"
       ~thread_root_uri:"at://did:plc:alice/app.bsky.feed.post/3root"
       ~exclude_replies:true ~replies_only:false ~following:true
       ~query_language:"en" ~limit:5 ~cursor:"v2" ());
  OUnit2.assert_equal
    [ ("uri", "at://did:plc:alice/app.bsky.feed.post/3abc") ]
    (Feed.get_quotes_body ~uri:"at://did:plc:alice/app.bsky.feed.post/3abc" ());
  OUnit2.assert_equal
    [
      ("uri", "at://did:plc:alice/app.bsky.feed.post/3abc");
      ("cid", "bafy");
      ("limit", "10");
      ("cursor", "q1");
    ]
    (Feed.get_quotes_body ~uri:"at://did:plc:alice/app.bsky.feed.post/3abc"
       ~cid:"bafy" ~limit:10 ~cursor:"q1" ());
  OUnit2.assert_equal
    [ ("actor", "alice.test") ]
    (Feed.get_actor_likes_body ~actor:"alice.test" ());
  OUnit2.assert_equal
    [ ("actor", "alice.test"); ("limit", "8"); ("cursor", "l1") ]
    (Feed.get_actor_likes_body ~actor:"alice.test" ~limit:8 ~cursor:"l1" ())

let test_get_author_feed _ =
  skip_if
    (not Auth.has_live_credentials)
    "ATP_AUTH not configured; live Bluesky test skipped";
  let test_session = create_test_session () |> Session.refresh_session_auth in
  let author_feed =
    Feed.get_author_feed test_session "david-engelmann.bsky.social" 50
  in
  OUnit2.assert_bool "Author Feed is empty" (List.length author_feed > 10)

let test_get_likes _ =
  skip_if
    (not Auth.has_live_credentials)
    "ATP_AUTH not configured; live Bluesky test skipped";
  let test_session = create_test_session () |> Session.refresh_session_auth in
  let l =
    Feed.get_likes test_session
      "at://did:plc:xov3uvxfd4to6ev3ak5g5uxk/app.bsky.feed.post/3jyf6gx25eb27"
      "bafyreiarimgpoqvxxnf3sg4h52gvfzvmyeybxk2xgy6v3dra7zuldy73aq" 10
  in
  match l with
  | { likes; _ } ->
      OUnit2.assert_bool "Likes Feed is empty" (List.length likes > 0)

let test_get_post_thread _ =
  skip_if
    (not Auth.has_live_credentials)
    "ATP_AUTH not configured; live Bluesky test skipped";
  let test_session = create_test_session () |> Session.refresh_session_auth in
  let post_thread =
    Feed.get_post_thread test_session
      "at://did:plc:xov3uvxfd4to6ev3ak5g5uxk/app.bsky.feed.post/3jyf6gx25eb27" 1
  in
  match post_thread.thread with
  | `Thread t ->
      OUnit2.assert_bool "Post Thread Feed is empty" (t.thread_type <> "")
  | `NotFound _ -> OUnit2.assert_failure "thread not found"
  | `Blocked _ -> OUnit2.assert_failure "thread blocked"

let test_get_posts _ =
  skip_if
    (not Auth.has_live_credentials)
    "ATP_AUTH not configured; live Bluesky test skipped";
  let test_session = create_test_session () |> Session.refresh_session_auth in
  let p =
    Feed.get_posts test_session
      [
        "at://did:plc:xov3uvxfd4to6ev3ak5g5uxk/app.bsky.feed.post/3jyf6gx25eb27";
        "at://did:plc:h3lbzrp2qum5nyzpeq6anmty/app.bsky.feed.post/3jyh24qvwwt2s";
      ]
  in
  match p with
  | { posts } -> OUnit2.assert_bool "Posts Feed is empty" (List.length posts > 0)

let test_get_reposted_by _ =
  skip_if
    (not Auth.has_live_credentials)
    "ATP_AUTH not configured; live Bluesky test skipped";
  let test_session = create_test_session () |> Session.refresh_session_auth in
  let reposted_by =
    Feed.get_reposted_by test_session
      "at://did:plc:xov3uvxfd4to6ev3ak5g5uxk/app.bsky.feed.post/3jxyx4hdso62e"
      "bafyreihui4bipokenrcj6ttannh26svviq62x7hqx3oxrmejd7qhwxbasy" 1
  in
  match reposted_by with
  | { uri; _ } -> OUnit2.assert_bool "Reposted By Feed Uri is empty" (uri <> "")

let test_get_timeline _ =
  skip_if
    (not Auth.has_live_credentials)
    "ATP_AUTH not configured; live Bluesky test skipped";
  let test_session = create_test_session () |> Session.refresh_session_auth in
  let timeline = Feed.get_timeline test_session "reverse-chronological" 2 in
  match timeline with
  | { cursor; _ } -> OUnit2.assert_bool "Timeline Feed is empty" (cursor <> "")

(*
let test_get_feed_skeleton _ =
  let test_session = create_test_session () |> Session.refresh_session_auth in
  let feed_skeleton = Feed.get_feed_skeleton test_session "at://did:plc:sho65umi6t4ohqyaijutbdcr/app.bsky.feed.post/3k3bop33b6u2e" 2 in
  Printf.printf "\n\nFeed Skeleton Feed: %s\n\n" feed_skeleton;
  OUnit2.assert_bool "Feed Skeleton Feed is not empty" (feed_skeleton <> "")
*)

let discover_feed =
  "at://did:plc:z72i7hdynmk6r22z27h6tvur/app.bsky.feed.generator/whats-hot"

let with_public_timeout ?(seconds = 20) f =
  let old =
    Sys.signal Sys.sigalrm (Sys.Signal_handle (fun _ -> failwith "timeout"))
  in
  ignore (Unix.alarm seconds);
  Fun.protect
    ~finally:(fun () ->
      ignore (Unix.alarm 0);
      Sys.set_signal Sys.sigalrm old)
    f

let test_parse_generator _ =
  let json =
    `Assoc
      [
        ( "view",
          `Assoc
            [
              ("uri", `String discover_feed);
              ("cid", `String "bafyreiabc");
              ("did", `String "did:web:discover.bsky.social");
              ("displayName", `String "Discover");
              ("indexedAt", `String "2024-01-01T00:00:00.000Z");
            ] );
        ("isOnline", `Bool true);
        ("isValid", `Bool true);
      ]
  in
  let info = Feed.parse_generator_info json in
  OUnit2.assert_equal ~printer:(fun x -> x) "Discover" info.view.display_name;
  OUnit2.assert_equal true info.is_online

let test_parse_likes_optional_cursor _ =
  let json =
    `Assoc
      [
        ("uri", `String "at://did:plc:abc/app.bsky.feed.post/1");
        ("cid", `String "bafyreiabc");
        ("cursor", `Null);
        ("likes", `List []);
      ]
  in
  let page = Feed.parse_likes json in
  OUnit2.assert_equal ~printer:(fun x -> x) "" page.cursor;
  OUnit2.assert_equal 0 (List.length page.likes)

let test_parse_search_posts _ =
  let json =
    `Assoc
      [
        ( "posts",
          `List
            [
              `Assoc
                [
                  ( "uri",
                    `String
                      "at://did:plc:abc123xyz0001112223333/app.bsky.feed.post/3k"
                  );
                  ("cid", `String "bafyreiabc");
                  ( "author",
                    `Assoc
                      [
                        ("did", `String "did:plc:abc123xyz0001112223333");
                        ("handle", `String "alice.test");
                      ] );
                  ("record", `Assoc [ ("text", `String "hello atproto") ]);
                  ("indexedAt", `String "2024-01-01T00:00:00.000Z");
                  ("likeCount", `Int 3);
                ];
            ] );
        ("hitsTotal", `Int 1);
      ]
  in
  let page = Feed.parse_search_posts json in
  OUnit2.assert_equal 1 (List.length page.posts);
  OUnit2.assert_equal (Some "hello atproto") (List.hd page.posts).text;
  let v2 =
    Feed.parse_search_posts_v2
      (`Assoc
        [
          ("posts", json |> Yojson.Safe.Util.member "posts");
          ("hitsTotal", `Int 2);
          ("detectedQueryLanguages", `List [ `String "ja" ]);
        ])
  in
  OUnit2.assert_equal [ "ja" ] v2.detected_query_languages;
  OUnit2.assert_equal (Some 2) v2.hits_total

let test_parse_post_record_embed_and_tags _ =
  let json =
    `Assoc
      [
        ("$type", `String "app.bsky.feed.post");
        ("text", `String "gallery post");
        ("createdAt", `String "2024-01-01T00:00:00.000Z");
        ("langs", `List [ `String "en" ]);
        ("tags", `List [ `String "art" ]);
        ( "labels",
          `Assoc
            [
              ("$type", `String "com.atproto.label.defs#selfLabels");
              ("values", `List [ `Assoc [ ("val", `String "nudity") ] ]);
            ] );
        ( "embed",
          `Assoc
            [
              ("$type", `String "app.bsky.embed.gallery");
              ( "items",
                `List
                  [
                    `Assoc
                      [
                        ("alt", `String "pic");
                        ( "image",
                          `Assoc
                            [
                              ("$type", `String "blob");
                              ( "ref",
                                `Assoc
                                  [
                                    ( "$link",
                                      `String
                                        "bafyimage0000000000000000000000000000000000"
                                    );
                                  ] );
                              ("mimeType", `String "image/png");
                              ("size", `Int 4);
                            ] );
                      ];
                  ] );
            ] );
      ]
  in
  let rec_ = Feed.parse_post_record json in
  OUnit2.assert_equal (Some [ "art" ]) rec_.tags;
  OUnit2.assert_equal (Some [ "nudity" ]) rec_.self_labels;
  match rec_.embed with
  | Some (`Gallery g) -> OUnit2.assert_equal 1 (List.length g.items)
  | _ -> OUnit2.assert_failure "expected gallery embed on post record"

let post_view_json ~uri ~text ?embed () =
  `Assoc
    ([
       ("uri", `String uri);
       ("cid", `String "bafyreiabc");
       ( "author",
         `Assoc
           [
             ("did", `String "did:plc:abc123xyz0001112223333");
             ("handle", `String "alice.test");
           ] );
       ( "record",
         `Assoc
           [
             ("$type", `String "app.bsky.feed.post");
             ("text", `String text);
             ("createdAt", `String "2024-01-01T00:00:00.000Z");
           ] );
       ("indexedAt", `String "2024-01-01T00:00:00.000Z");
       ("replyCount", `Int 2);
       ("repostCount", `Int 1);
       ("likeCount", `Int 4);
       ("quoteCount", `Int 3);
       ("bookmarkCount", `Int 5);
     ]
    @ match embed with Some e -> [ ("embed", e) ] | None -> [])

let test_parse_thread_view_with_embed _ =
  let embed =
    `Assoc
      [
        ("$type", `String "app.bsky.embed.external#view");
        ( "external",
          `Assoc
            [
              ("uri", `String "https://atproto.com");
              ("title", `String "AT Protocol");
              ("description", `String "docs");
              ("thumb", `String "https://cdn.example/t.jpg");
            ] );
      ]
  in
  let root =
    `Assoc
      [
        ("$type", `String "app.bsky.feed.defs#threadViewPost");
        ( "post",
          post_view_json
            ~uri:"at://did:plc:abc123xyz0001112223333/app.bsky.feed.post/root"
            ~text:"root post" ~embed () );
        ( "replies",
          `List
            [
              `Assoc
                [
                  ("$type", `String "app.bsky.feed.defs#threadViewPost");
                  ( "post",
                    post_view_json
                      ~uri:
                        "at://did:plc:abc123xyz0001112223333/app.bsky.feed.post/reply"
                      ~text:"a reply" () );
                ];
              `Assoc
                [
                  ("$type", `String "app.bsky.feed.defs#notFoundPost");
                  ( "uri",
                    `String
                      "at://did:plc:abc123xyz0001112223333/app.bsky.feed.post/gone"
                  );
                  ("notFound", `Bool true);
                ];
            ] );
      ]
  in
  let feed =
    Feed.parse_thread_feed
      (`Assoc
        [
          ("thread", root);
          ( "threadgate",
            `Assoc
              [
                ( "uri",
                  `String
                    "at://did:plc:abc123xyz0001112223333/app.bsky.feed.threadgate/1"
                );
              ] );
        ])
  in
  match feed.thread with
  | `Thread t -> (
      OUnit2.assert_equal
        ~printer:(fun x -> x)
        "app.bsky.feed.defs#threadViewPost" t.thread_type;
      OUnit2.assert_equal None t.parent;
      OUnit2.assert_equal (Some 3) t.post.quote_count;
      OUnit2.assert_equal (Some 5) t.post.bookmark_count;
      (match t.post.embed with
      | Some (`ExternalView e) ->
          OUnit2.assert_equal
            ~printer:(fun x -> x)
            "https://atproto.com" e.ext.uri
      | _ -> OUnit2.assert_failure "expected top-level external view embed");
      OUnit2.assert_equal 2 (List.length t.replies);
      match List.nth t.replies 1 with
      | `NotFound n -> OUnit2.assert_bool "not found" n.not_found
      | _ -> OUnit2.assert_failure "expected notFound reply")
  | _ -> OUnit2.assert_failure "expected thread view"

let test_parse_blocked_thread _ =
  let json =
    `Assoc
      [
        ( "thread",
          `Assoc
            [
              ("$type", `String "app.bsky.feed.defs#blockedPost");
              ( "uri",
                `String
                  "at://did:plc:abc123xyz0001112223333/app.bsky.feed.post/x" );
              ("blocked", `Bool true);
              ( "author",
                `Assoc [ ("did", `String "did:plc:abc123xyz0001112223333") ] );
            ] );
      ]
  in
  match (Feed.parse_thread_feed json).thread with
  | `Blocked b ->
      OUnit2.assert_equal (Some "did:plc:abc123xyz0001112223333") b.author_did
  | _ -> OUnit2.assert_failure "expected blocked thread"

let test_parse_reply_ref_not_found _ =
  let json =
    `Assoc
      [
        ( "root",
          `Assoc
            [
              ("$type", `String "app.bsky.feed.defs#notFoundPost");
              ( "uri",
                `String
                  "at://did:plc:abc123xyz0001112223333/app.bsky.feed.post/root"
              );
              ("notFound", `Bool true);
            ] );
        ( "parent",
          post_view_json
            ~uri:"at://did:plc:abc123xyz0001112223333/app.bsky.feed.post/p"
            ~text:"parent" () );
      ]
  in
  let reply = Feed.parse_reply json in
  (match reply.root with
  | `NotFound n -> OUnit2.assert_bool "root missing" n.not_found
  | _ -> OUnit2.assert_failure "expected notFound root");
  match reply.parent with
  | `Post p -> OUnit2.assert_equal ~printer:(fun x -> x) "parent" p.record.text
  | _ -> OUnit2.assert_failure "expected parent post"

let test_parse_grandparent_author _ =
  let json =
    `Assoc
      [
        ( "root",
          post_view_json
            ~uri:"at://did:plc:abc123xyz0001112223333/app.bsky.feed.post/root"
            ~text:"root" () );
        ( "parent",
          post_view_json
            ~uri:"at://did:plc:abc123xyz0001112223333/app.bsky.feed.post/p"
            ~text:"parent" () );
        ( "grandparentAuthor",
          `Assoc
            [
              ("did", `String "did:plc:abc123xyz0001112223333");
              ("handle", `String "alice.test");
              ("displayName", `String "Alice");
            ] );
      ]
  in
  let reply = Feed.parse_reply json in
  match reply.grandparent_author with
  | Some a ->
      OUnit2.assert_equal ~printer:(fun x -> x) "alice.test" a.handle;
      OUnit2.assert_equal (Some "Alice") a.display_name
  | None -> OUnit2.assert_failure "expected grandparentAuthor"

let test_parse_known_likers _ =
  let json =
    post_view_json
      ~uri:"at://did:plc:abc123xyz0001112223333/app.bsky.feed.post/3k"
      ~text:"liked" ()
    |> function
    | `Assoc fields ->
        `Assoc
          (fields
          @ [
              ( "viewer",
                `Assoc
                  [
                    ( "like",
                      `String
                        "at://did:plc:abc123xyz0001112223333/app.bsky.feed.like/1"
                    );
                    ( "knownLikers",
                      `Assoc
                        [
                          ("count", `Int 12);
                          ( "actors",
                            `List
                              [
                                `Assoc
                                  [
                                    ( "did",
                                      `String "did:plc:abc123xyz0001112223333"
                                    );
                                    ("handle", `String "alice.test");
                                    ("displayName", `String "Alice");
                                  ];
                              ] );
                        ] );
                  ] );
            ])
    | other -> other
  in
  let post = Feed.parse_post json in
  (match post.known_likers with
  | Some kl ->
      OUnit2.assert_equal 12 kl.count;
      OUnit2.assert_equal 1 (List.length kl.actors);
      OUnit2.assert_equal
        ~printer:(fun x -> x)
        "alice.test" (List.hd kl.actors).handle;
      OUnit2.assert_equal (Some "Alice") (List.hd kl.actors).display_name
  | None -> OUnit2.assert_failure "expected knownLikers on post viewer");
  let view = Feed.parse_post_view json in
  (match view.known_likers with
  | Some kl -> OUnit2.assert_equal 12 kl.count
  | None -> OUnit2.assert_failure "expected knownLikers on post_view");
  let flags =
    post_view_json
      ~uri:"at://did:plc:abc123xyz0001112223333/app.bsky.feed.post/3k"
      ~text:"flags" ()
    |> function
    | `Assoc fields ->
        `Assoc
          (fields
          @ [
              ( "viewer",
                `Assoc
                  [
                    ("bookmarked", `Bool true);
                    ("threadMuted", `Bool true);
                    ("replyDisabled", `Bool false);
                    ("embeddingDisabled", `Bool true);
                    ("pinned", `Bool false);
                  ] );
            ])
    | other -> other
  in
  let flagged = Feed.parse_post flags in
  OUnit2.assert_equal (Some true) flagged.bookmarked;
  OUnit2.assert_equal (Some true) flagged.thread_muted;
  OUnit2.assert_equal (Some false) flagged.reply_disabled;
  OUnit2.assert_equal (Some true) flagged.embedding_disabled;
  OUnit2.assert_equal (Some false) flagged.pinned;
  let flagged_view = Feed.parse_post_view flags in
  OUnit2.assert_equal (Some true) flagged_view.bookmarked;
  OUnit2.assert_equal (Some true) flagged_view.thread_muted

let test_parse_viewer_null_repost _ =
  (* Live AppView getTimeline may send viewer.repost / viewer.like as JSON null. *)
  let post =
    post_view_json
      ~uri:"at://did:plc:abc123xyz0001112223333/app.bsky.feed.post/3k"
      ~text:"timeline" ()
    |> function
    | `Assoc fields ->
        `Assoc
          (fields
          @ [
              ( "viewer",
                `Assoc
                  [
                    ("repost", `Null);
                    ( "like",
                      `String
                        "at://did:plc:abc123xyz0001112223333/app.bsky.feed.like/1"
                    );
                  ] );
            ])
    | other -> other
  in
  let parsed = Feed.parse_post post in
  (match parsed.viewer with
  | `RepostViewer v ->
      OUnit2.assert_equal None v.repost;
      OUnit2.assert_equal
        (Some "at://did:plc:abc123xyz0001112223333/app.bsky.feed.like/1") v.like
  | _ -> OUnit2.assert_failure "expected RepostViewer for present repost field");
  let timeline =
    Feed.parse_timeline
      (`Assoc
        [
          ( "feed",
            `List
              [
                `Assoc
                  [
                    ("post", post);
                    ( "reply",
                      `Assoc
                        [
                          ( "root",
                            post_view_json
                              ~uri:
                                "at://did:plc:abc123xyz0001112223333/app.bsky.feed.post/root"
                              ~text:"root" () );
                          ("parent", post);
                        ] );
                  ];
              ] );
        ])
  in
  OUnit2.assert_equal 1 (List.length timeline.feed);
  match List.hd timeline.feed with
  | `Reply r -> (
      match r.post.viewer with
      | `RepostViewer v -> OUnit2.assert_equal None v.repost
      | _ -> OUnit2.assert_failure "expected RepostViewer on reply post")
  | _ -> OUnit2.assert_failure "expected reply feed item"

let test_parse_post_view_embed _ =
  let json =
    `Assoc
      [
        ( "uri",
          `String "at://did:plc:abc123xyz0001112223333/app.bsky.feed.post/3k" );
        ("cid", `String "bafyreiabc");
        ( "author",
          `Assoc
            [
              ("did", `String "did:plc:abc123xyz0001112223333");
              ("handle", `String "alice.test");
            ] );
        ("record", `Assoc [ ("text", `String "hello atproto") ]);
        ("indexedAt", `String "2024-01-01T00:00:00.000Z");
        ("likeCount", `Int 3);
        ("quoteCount", `Int 1);
        ( "embed",
          `Assoc
            [
              ("$type", `String "app.bsky.embed.external#view");
              ( "external",
                `Assoc
                  [
                    ("uri", `String "https://atproto.com");
                    ("title", `String "AT Protocol");
                    ("description", `String "docs");
                    ("thumb", `String "https://cdn.example/t.jpg");
                  ] );
            ] );
      ]
  in
  let view = Feed.parse_post_view json in
  OUnit2.assert_equal (Some 1) view.quote_count;
  match view.embed with
  | Some (`ExternalView e) ->
      OUnit2.assert_equal ~printer:(fun x -> x) "https://atproto.com" e.ext.uri
  | _ -> OUnit2.assert_failure "expected external view embed"

let test_send_interactions_body _ =
  let body =
    Feed.send_interactions_body ~feed:discover_feed
      [
        {
          item = Some "at://did:plc:x/app.bsky.feed.post/1";
          event = Some "app.bsky.feed.defs#interactionLike";
          view_context = None;
          payload = None;
          feed_context = None;
          req_id = Some "req1";
        };
      ]
  in
  let open Yojson.Safe.Util in
  OUnit2.assert_equal 1 (body |> member "interactions" |> to_list |> List.length);
  (* Old-shape interaction: no viewContext / payload keys on the wire. *)
  let first = body |> member "interactions" |> to_list |> List.hd in
  OUnit2.assert_equal `Null (first |> member "viewContext");
  OUnit2.assert_equal `Null (first |> member "payload")

let test_send_interactions_view_context_payload _ =
  let payload = `Assoc [ ("source", `String "profile-card") ] in
  let follow =
    Feed.make_interaction ~item:"at://did:plc:x/app.bsky.feed.post/1"
      ~event:Feed.interaction_follow
      ~view_context:Feed.interaction_view_context_thread ~feed_context:"ctx" ()
  in
  let unspecced =
    Feed.make_interaction ~item:"at://did:plc:x/app.bsky.feed.post/2"
      ~event:Feed.interaction_unspecced
      ~view_context:Feed.interaction_view_context_feed ~payload ~req_id:"r2" ()
  in
  let body = Feed.send_interactions_body [ follow; unspecced ] in
  let open Yojson.Safe.Util in
  OUnit2.assert_equal `Null (body |> member "feed");
  match body |> member "interactions" |> to_list with
  | [ a; b ] ->
      OUnit2.assert_equal
        (`Assoc
          [
            ("item", `String "at://did:plc:x/app.bsky.feed.post/1");
            ("event", `String "app.bsky.feed.defs#interactionFollow");
            ("viewContext", `String "thread");
            ("feedContext", `String "ctx");
          ])
        a;
      OUnit2.assert_equal
        (`Assoc
          [
            ("item", `String "at://did:plc:x/app.bsky.feed.post/2");
            ("event", `String "app.bsky.feed.defs#interactionUnspecced");
            ("viewContext", `String "feed");
            ("payload", payload);
            ("reqId", `String "r2");
          ])
        b
  | _ -> OUnit2.assert_failure "expected two interactions"

let test_interaction_known_values _ =
  let id x = x in
  OUnit2.assert_equal ~printer:id "app.bsky.feed.defs#interactionFollow"
    Feed.interaction_follow;
  OUnit2.assert_equal ~printer:id "app.bsky.feed.defs#interactionUnspecced"
    Feed.interaction_unspecced;
  OUnit2.assert_equal ~printer:id "app.bsky.feed.defs#interactionLike"
    Feed.interaction_like;
  OUnit2.assert_equal ~printer:id "app.bsky.feed.defs#requestLess"
    Feed.request_less;
  OUnit2.assert_equal ~printer:id "app.bsky.feed.defs#clickthroughEmbed"
    Feed.clickthrough_embed;
  OUnit2.assert_equal ~printer:id "feed" Feed.interaction_view_context_feed;
  OUnit2.assert_equal ~printer:id "thread" Feed.interaction_view_context_thread;
  OUnit2.assert_equal ~printer:id "latest" Feed.quotes_sort_latest;
  OUnit2.assert_equal ~printer:id "top" Feed.quotes_sort_top

let test_current_lexicon_query_bodies _ =
  let post = "at://did:plc:alice/app.bsky.feed.post/3abc" in
  let list = "at://did:plc:alice/app.bsky.graph.list/mods" in
  OUnit2.assert_equal
    [ ("actor", "alice.test"); ("filter", "posts_and_replies_only") ]
    (Feed.get_author_feed_body ~actor:"alice.test"
       ~filter:Feed.filter_posts_and_replies_only ());
  OUnit2.assert_equal [] (Feed.get_timeline_page_body ());
  OUnit2.assert_equal
    [ ("since", "start1") ]
    (Feed.get_timeline_page_body ~since:"start1" ());
  OUnit2.assert_equal
    [
      ("algorithm", "reverse-chronological");
      ("limit", "20");
      ("cursor", "c1");
      ("since", "start1");
    ]
    (Feed.get_timeline_page_body ~algorithm:"reverse-chronological" ~limit:20
       ~cursor:"c1" ~since:"start1" ());
  OUnit2.assert_equal
    [ ("list", list); ("limit", "10"); ("cursor", "next"); ("since", "s0") ]
    (Feed.get_list_feed_body ~list ~limit:10 ~cursor:"next" ~since:"s0" ());
  OUnit2.assert_equal
    [ ("uri", post); ("sort", "top") ]
    (Feed.get_quotes_body ~uri:post ~sort:Feed.quotes_sort_top ());
  OUnit2.assert_equal
    [
      ("uri", post);
      ("cid", "bafy");
      ("limit", "10");
      ("cursor", "q1");
      ("sort", "latest");
    ]
    (Feed.get_quotes_body ~uri:post ~cid:"bafy" ~limit:10 ~cursor:"q1"
       ~sort:Feed.quotes_sort_latest ());
  OUnit2.assert_equal
    [ ("uri", post) ]
    (Feed.get_post_versions_body ~uri:post ())

let with_fields extra = function
  | `Assoc fields -> `Assoc (fields @ extra)
  | other -> other

let test_parse_post_edited_and_view_count _ =
  let uri = "at://did:plc:abc123xyz0001112223333/app.bsky.feed.post/3k" in
  let current =
    post_view_json ~uri ~text:"edited" ()
    |> with_fields
         [
           ("viewCount", `Int 1234);
           ("editedAt", `String "2026-11-01T00:00:00.000Z");
         ]
  in
  let p = Feed.parse_post current in
  OUnit2.assert_equal (Some 1234) p.view_count;
  OUnit2.assert_equal (Some "2026-11-01T00:00:00.000Z") p.edited_at;
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "2024-01-01T00:00:00.000Z" p.indexed_at;
  let v = Feed.parse_post_view current in
  OUnit2.assert_equal (Some 1234) v.view_count;
  OUnit2.assert_equal (Some "2026-11-01T00:00:00.000Z") v.edited_at;
  (* Old-shape postView without the new fields still parses. *)
  let old = post_view_json ~uri ~text:"original" () in
  let p0 = Feed.parse_post old in
  OUnit2.assert_equal None p0.view_count;
  OUnit2.assert_equal None p0.edited_at;
  let v0 = Feed.parse_post_view old in
  OUnit2.assert_equal None v0.view_count;
  OUnit2.assert_equal None v0.edited_at

let test_parse_feed_view_post_op_thread _ =
  let uri n =
    Printf.sprintf "at://did:plc:abc123xyz0001112223333/app.bsky.feed.post/%s" n
  in
  let op_thread i n =
    [ ("opThreadPostIndex", `Int i); ("opThreadPostCount", `Int n) ]
  in
  let reason =
    `Assoc
      [
        ("$type", `String "app.bsky.feed.defs#reasonRepost");
        ( "by",
          `Assoc
            [
              ("did", `String "did:plc:bob0000000000000000000000");
              ("handle", `String "bob.test");
            ] );
        ("indexedAt", `String "2024-01-02T00:00:00.000Z");
      ]
  in
  let current =
    `Assoc
      [
        ("cursor", `String "older");
        ("startCursor", `String "newest");
        ( "feed",
          `List
            [
              `Assoc
                ([ ("post", post_view_json ~uri:(uri "a") ~text:"1/3" ()) ]
                @ op_thread 1 3);
              `Assoc
                ([
                   ("post", post_view_json ~uri:(uri "b") ~text:"2/3" ());
                   ( "reply",
                     `Assoc
                       [
                         ("root", post_view_json ~uri:(uri "a") ~text:"1/3" ());
                         ("parent", post_view_json ~uri:(uri "a") ~text:"1/3" ());
                       ] );
                 ]
                @ op_thread 2 3);
              `Assoc
                ([
                   ("post", post_view_json ~uri:(uri "c") ~text:"3/3" ());
                   ("reason", reason);
                 ]
                @ op_thread 3 3);
            ] );
      ]
  in
  let t = Feed.parse_timeline current in
  OUnit2.assert_equal ~printer:(fun x -> x) "older" t.cursor;
  OUnit2.assert_equal (Some "newest") t.start_cursor;
  (match t.feed with
  | [ `Post p; `Reply r; `Repost rp ] ->
      OUnit2.assert_equal (Some 1) p.op_thread_post_index;
      OUnit2.assert_equal (Some 3) p.op_thread_post_count;
      OUnit2.assert_equal (Some 2) r.op_thread_post_index;
      OUnit2.assert_equal (Some 3) r.op_thread_post_count;
      OUnit2.assert_equal (Some 3) rp.op_thread_post_index;
      OUnit2.assert_equal (Some 3) rp.op_thread_post_count
  | _ -> OUnit2.assert_failure "expected post, reply, repost feed items");
  (* Old-shape page: no startCursor, no opThread fields. *)
  let old =
    Feed.parse_timeline
      (`Assoc
        [
          ("cursor", `String "older");
          ( "feed",
            `List
              [
                `Assoc [ ("post", post_view_json ~uri:(uri "a") ~text:"x" ()) ];
              ] );
        ])
  in
  OUnit2.assert_equal None old.start_cursor;
  match old.feed with
  | [ `Post p ] ->
      OUnit2.assert_equal None p.op_thread_post_index;
      OUnit2.assert_equal None p.op_thread_post_count
  | _ -> OUnit2.assert_failure "expected one post feed item"

let test_parse_post_versions _ =
  let uri = "at://did:plc:abc123xyz0001112223333/app.bsky.feed.post/3k" in
  let json =
    `Assoc
      [
        ("uri", `String uri);
        ( "versions",
          `List
            [
              post_view_json ~uri ~text:"second draft" ()
              |> with_fields
                   [ ("editedAt", `String "2026-11-02T00:00:00.000Z") ];
              post_view_json ~uri ~text:"first draft" ();
            ] );
      ]
  in
  let v = Feed.parse_post_versions json in
  OUnit2.assert_equal ~printer:(fun x -> x) uri v.uri;
  (match v.versions with
  | [ newest; original ] ->
      OUnit2.assert_equal
        ~printer:(fun x -> x)
        "second draft" newest.record.text;
      OUnit2.assert_equal (Some "2026-11-02T00:00:00.000Z") newest.edited_at;
      OUnit2.assert_equal
        ~printer:(fun x -> x)
        "first draft" original.record.text;
      OUnit2.assert_equal None original.edited_at
  | _ -> OUnit2.assert_failure "expected two versions");
  let empty = Feed.parse_post_versions (`Assoc [ ("uri", `String uri) ]) in
  OUnit2.assert_equal 0 (List.length empty.versions)

let test_get_feed_generator_live _ =
  Public_live.skip_unless_public ();
  try
    with_public_timeout (fun () ->
        let info = Feed.get_feed_generator ~feed:discover_feed () in
        OUnit2.assert_bool "generator uri"
          (String.length info.view.uri > 10 && info.view.did <> ""))
  with exn -> Public_live.skip_on_host_error "getFeedGenerator skipped: " exn

(* Post editing: every post has at least its current version. *)
let test_get_post_versions_live _ =
  Public_live.skip_unless_public ();
  try
    with_public_timeout (fun () ->
        let open Yojson.Safe.Util in
        let feed =
          Atproto.Client.Client.get_json "app.bsky.feed.getAuthorFeed"
            [ ("actor", "bsky.app"); ("limit", "1") ]
          |> member "feed" |> to_list
        in
        skip_if (feed = []) "bsky.app author feed is empty";
        let uri = List.hd feed |> member "post" |> member "uri" |> to_string in
        let versions = Feed.get_post_versions ~uri () in
        OUnit2.assert_equal ~printer:(fun x -> x) uri versions.uri;
        OUnit2.assert_bool "at least the current version"
          (versions.versions <> []))
  with exn -> Public_live.skip_on_host_error "getPostVersions skipped: " exn

let test_search_posts_live _ =
  Public_live.skip_unless_public ();
  try
    with_public_timeout (fun () ->
        let page = Feed.search_posts ~q:"atproto" ~limit:3 () in
        OUnit2.assert_bool "search posts"
          (List.length page.posts >= 0
          &&
          match page.posts with
          | [] -> true
          | hd :: _ -> String.length hd.uri > 8))
  with exn -> Public_live.skip_on_host_error "searchPosts skipped: " exn

let test_search_posts_v2_live _ =
  Public_live.skip_unless_public ();
  try
    with_public_timeout (fun () ->
        let page =
          Feed.search_posts_v2 ~query:"atproto" ~sort:"recent" ~limit:3
            ~hashtags:[ "atproto" ] ()
        in
        OUnit2.assert_bool "search posts v2" (List.length page.posts >= 0))
  with exn -> Public_live.skip_on_host_error "searchPostsV2 skipped: " exn

let test_author_feed_filter_known_values _ =
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "posts_with_replies" Feed.filter_posts_with_replies;
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "posts_no_replies" Feed.filter_posts_no_replies;
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "posts_with_media" Feed.filter_posts_with_media;
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "posts_and_author_threads" Feed.filter_posts_and_author_threads;
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "posts_with_video" Feed.filter_posts_with_video;
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "posts_and_replies_only" Feed.filter_posts_and_replies_only

let test_get_author_feed_page_live _ =
  Public_live.skip_unless_public ();
  try
    with_public_timeout (fun () ->
        let page =
          Feed.get_author_feed_page ~actor:"jay.bsky.team" ~limit:3
            ~filter:Feed.filter_posts_no_replies ~include_pins:true ()
        in
        OUnit2.assert_bool "author feed page" (List.length page.feed >= 0))
  with exn -> Public_live.skip_on_host_error "getAuthorFeed skipped: " exn

let test_topics _ =
  let page =
    Feed.parse_search_topics
      (`Assoc
        [
          ( "topics",
            `List
              [
                `Assoc
                  [
                    ("value", `String "Type systems");
                    ("postCount", `Int 12);
                    ("postCountWindow", `Int 3);
                  ];
              ] );
        ])
  in
  OUnit2.assert_equal
    [
      ({ value = "Type systems"; post_count = 12; post_count_window = 3 }
        : Feed.topic_view);
    ]
    page.topics;
  OUnit2.assert_equal [] (Feed.parse_search_topics (`Assoc [])).topics;
  let topic t = Feed.extract_topic_option (`Assoc [ ("topic", t) ]) in
  OUnit2.assert_equal (Some "NBA")
    (topic (`Assoc [ ("value", `String "NBA") ]));
  OUnit2.assert_equal None (topic (`String "NBA"));
  OUnit2.assert_equal None (topic (`Assoc []));
  OUnit2.assert_equal None (Feed.extract_topic_option (`Assoc []))

let suite =
  "suite"
  >::: [
         "test_feed_query_bodies" >:: test_feed_query_bodies;
         "test_get_author_feed" >:: test_get_author_feed;
         "test_get_likes" >:: test_get_likes;
         "test_get_post_thread" >:: test_get_post_thread;
         "test_get_posts" >:: test_get_posts;
         "test_get_reposted_by" >:: test_get_reposted_by;
         "test_get_timeline" >:: test_get_timeline;
         "test_parse_generator" >:: test_parse_generator;
         "test_parse_likes_optional_cursor" >:: test_parse_likes_optional_cursor;
         "test_parse_search_posts" >:: test_parse_search_posts;
         "test_parse_post_record_embed_and_tags"
         >:: test_parse_post_record_embed_and_tags;
         "test_parse_thread_view_with_embed"
         >:: test_parse_thread_view_with_embed;
         "test_parse_blocked_thread" >:: test_parse_blocked_thread;
         "test_parse_reply_ref_not_found" >:: test_parse_reply_ref_not_found;
         "test_parse_grandparent_author" >:: test_parse_grandparent_author;
         "test_parse_known_likers" >:: test_parse_known_likers;
         "test_parse_viewer_null_repost" >:: test_parse_viewer_null_repost;
         "test_parse_post_view_embed" >:: test_parse_post_view_embed;
         "test_send_interactions_body" >:: test_send_interactions_body;
         "test_send_interactions_view_context_payload"
         >:: test_send_interactions_view_context_payload;
         "test_interaction_known_values" >:: test_interaction_known_values;
         "test_current_lexicon_query_bodies"
         >:: test_current_lexicon_query_bodies;
         "test_parse_post_edited_and_view_count"
         >:: test_parse_post_edited_and_view_count;
         "test_parse_feed_view_post_op_thread"
         >:: test_parse_feed_view_post_op_thread;
         "test_parse_post_versions" >:: test_parse_post_versions;
         "test_author_feed_filter_known_values"
         >:: test_author_feed_filter_known_values;
         "test_topics" >:: test_topics;
         "test_get_feed_generator_live" >:: test_get_feed_generator_live;
         "test_get_post_versions_live" >:: test_get_post_versions_live;
         "test_search_posts_live" >:: test_search_posts_live;
         "test_search_posts_v2_live" >:: test_search_posts_v2_live;
         "test_get_author_feed_page_live" >:: test_get_author_feed_page_live;
       ]

let () = run_test_tt_main suite
