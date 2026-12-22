open OUnit2
open Atproto.Unspecced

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

let test_search_skeleton_bodies _ =
  OUnit2.assert_equal
    [ ("q", "atproto") ]
    (Unspecced.search_posts_skeleton_body ~q:"atproto" ());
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
      ("viewer", "did:plc:abc123xyz0001112223333");
      ("limit", "5");
      ("cursor", "s1");
    ]
    (Unspecced.search_posts_skeleton_body ~q:"atproto" ~sort:"latest"
       ~since:"2024-01-01T00:00:00.000Z" ~until:"2024-02-01T00:00:00.000Z"
       ~mentions:"alice.test" ~author:"bob.test" ~lang:"en" ~domain:"bsky.app"
       ~url:"https://atproto.com" ~viewer:"did:plc:abc123xyz0001112223333"
       ~limit:5 ~cursor:"s1" ());
  OUnit2.assert_equal
    [ ("q", "alice") ]
    (Unspecced.search_actors_skeleton_body ~q:"alice" ());
  OUnit2.assert_equal
    [
      ("q", "alice");
      ("viewer", "did:plc:abc123xyz0001112223333");
      ("typeahead", "true");
      ("limit", "3");
      ("cursor", "a1");
    ]
    (Unspecced.search_actors_skeleton_body ~q:"alice"
       ~viewer:"did:plc:abc123xyz0001112223333" ~typeahead:true ~limit:3
       ~cursor:"a1" ());
  OUnit2.assert_equal
    [ ("q", "bluesky") ]
    (Unspecced.search_starter_packs_skeleton_body ~q:"bluesky" ());
  OUnit2.assert_equal
    [
      ("q", "bluesky");
      ("viewer", "did:plc:abc123xyz0001112223333");
      ("limit", "5");
      ("cursor", "p1");
    ]
    (Unspecced.search_starter_packs_skeleton_body ~q:"bluesky"
       ~viewer:"did:plc:abc123xyz0001112223333" ~limit:5 ~cursor:"p1" ())

let test_suggestion_thread_bodies _ =
  OUnit2.assert_equal [] (Unspecced.get_suggestions_skeleton_body ());
  OUnit2.assert_equal
    [
      ("viewer", "did:plc:abc123xyz0001112223333");
      ("limit", "8");
      ("cursor", "c1");
      ("relativeToDid", "did:plc:rel000111222333444555666");
    ]
    (Unspecced.get_suggestions_skeleton_body
       ~viewer:"did:plc:abc123xyz0001112223333" ~limit:8 ~cursor:"c1"
       ~relative_to_did:"did:plc:rel000111222333444555666" ());
  OUnit2.assert_equal [] (Unspecced.get_suggested_users_body ());
  OUnit2.assert_equal
    [ ("category", "news"); ("limit", "5") ]
    (Unspecced.get_suggested_users_body ~category:"news" ~limit:5 ());
  OUnit2.assert_equal [] (Unspecced.get_suggested_users_skeleton_body ());
  OUnit2.assert_equal
    [
      ("viewer", "did:plc:abc123xyz0001112223333");
      ("category", "sports");
      ("limit", "4");
    ]
    (Unspecced.get_suggested_users_skeleton_body
       ~viewer:"did:plc:abc123xyz0001112223333" ~category:"sports" ~limit:4 ());
  OUnit2.assert_equal
    [ ("anchor", "at://did:plc:alice/app.bsky.feed.post/3abc") ]
    (Unspecced.get_post_thread_v2_body
       ~anchor:"at://did:plc:alice/app.bsky.feed.post/3abc" ());
  OUnit2.assert_equal
    [
      ("anchor", "at://did:plc:alice/app.bsky.feed.post/3abc");
      ("above", "true");
      ("below", "2");
      ("branchingFactor", "3");
      ("sort", "oldest");
    ]
    (Unspecced.get_post_thread_v2_body
       ~anchor:"at://did:plc:alice/app.bsky.feed.post/3abc" ~above:true ~below:2
       ~branching_factor:3 ~sort:"oldest" ())

let test_parse_skeleton_posts _ =
  let json =
    `Assoc
      [
        ("hitsTotal", `Int 2);
        ( "posts",
          `List
            [
              `Assoc
                [
                  ( "uri",
                    `String
                      "at://did:plc:abc123xyz0001112223333/app.bsky.feed.post/3k"
                  );
                ];
            ] );
      ]
  in
  let page = Unspecced.parse_skeleton_posts json in
  OUnit2.assert_equal (Some 2) page.hits_total;
  OUnit2.assert_equal 1 (List.length page.posts)

let test_parse_trending _ =
  let json =
    `Assoc
      [
        ( "topics",
          `List
            [
              `Assoc
                [
                  ("topic", `String "atproto");
                  ("link", `String "/search?q=atproto");
                ];
            ] );
        ("suggested", `List []);
      ]
  in
  let t = Unspecced.parse_trending_topics json in
  OUnit2.assert_equal ~printer:(fun x -> x) "atproto" (List.hd t.topics).topic

let test_parse_popular _ =
  let json =
    `Assoc
      [
        ( "feeds",
          `List
            [
              `Assoc
                [
                  ( "uri",
                    `String
                      "at://did:plc:z72i7hdynmk6r22z27h6tvur/app.bsky.feed.generator/whats-hot"
                  );
                  ("cid", `String "bafyreiabc");
                  ("did", `String "did:web:discover.bsky.social");
                  ("displayName", `String "Discover");
                  ("indexedAt", `String "2024-01-01T00:00:00.000Z");
                ];
            ] );
      ]
  in
  let gens = Unspecced.parse_generators json in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "Discover" (List.hd gens.feeds).display_name

let test_parse_tagged_and_age _ =
  let tagged =
    Unspecced.parse_tagged_suggestions
      (`Assoc
        [
          ( "suggestions",
            `List
              [
                `Assoc
                  [
                    ("tag", `String "news");
                    ("subjectType", `String "feed");
                    ( "subject",
                      `String
                        "at://did:plc:z72i7hdynmk6r22z27h6tvur/app.bsky.feed.generator/whats-hot"
                    );
                  ];
              ] );
        ])
  in
  OUnit2.assert_equal 1 (List.length tagged.suggestions);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "news" (List.hd tagged.suggestions).tag;
  let aa =
    Unspecced.parse_age_assurance_state
      (`Assoc
        [
          ("status", `String "pending");
          ("lastInitiatedAt", `String "2026-01-01T00:00:00.000Z");
        ])
  in
  OUnit2.assert_equal ~printer:(fun x -> x) "pending" aa.status;
  let body =
    Unspecced.init_age_assurance_body ~email:"user@example.com" ~language:"en"
      ~country_code:"US"
  in
  let open Yojson.Safe.Util in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "US"
    (body |> member "countryCode" |> to_string)

let test_parse_trends_and_skeletons _ =
  let trends =
    Unspecced.parse_trends
      (`Assoc
        [
          ( "trends",
            `List
              [
                `Assoc
                  [
                    ("topic", `String "atproto");
                    ("displayName", `String "AT Protocol");
                    ("link", `String "/topic/atproto");
                    ("startedAt", `String "2026-01-01T00:00:00.000Z");
                    ("postCount", `Int 42);
                    ("status", `String "hot");
                    ( "actors",
                      `List
                        [
                          `Assoc
                            [
                              ("did", `String "did:plc:abc123xyz0001112223333");
                            ];
                        ] );
                  ];
              ] );
          ("recIdStr", `String "snow-1");
        ])
  in
  OUnit2.assert_equal 1 (List.length trends.trends);
  OUnit2.assert_equal 42 (List.hd trends.trends).post_count;
  OUnit2.assert_equal (Some "snow-1") trends.rec_id_str;
  let skel =
    Unspecced.parse_trends_skeleton
      (`Assoc
        [
          ( "trends",
            `List
              [
                `Assoc
                  [
                    ("topic", `String "ocaml");
                    ("displayName", `String "OCaml");
                    ("link", `String "/topic/ocaml");
                    ("startedAt", `String "2026-01-01T00:00:00.000Z");
                    ("postCount", `Int 3);
                    ("dids", `List [ `String "did:plc:abc123xyz0001112223333" ]);
                  ];
              ] );
        ])
  in
  OUnit2.assert_equal 1 (List.length (List.hd skel.trends).dids);
  let feeds =
    Unspecced.parse_uri_list
      (`Assoc
        [
          ( "feeds",
            `List
              [
                `String
                  "at://did:plc:z72i7hdynmk6r22z27h6tvur/app.bsky.feed.generator/whats-hot";
              ] );
        ])
      "feeds"
  in
  OUnit2.assert_equal 1 (List.length feeds.uris);
  let dids =
    Unspecced.parse_did_skeleton
      (`Assoc
        [
          ("dids", `List [ `String "did:plc:abc123xyz0001112223333" ]);
          ("recIdStr", `String "r2");
        ])
  in
  OUnit2.assert_equal (Some "r2") dids.rec_id_str

let test_parse_thread_v2 _ =
  let item =
    `Assoc
      [
        ( "uri",
          `String "at://did:plc:abc123xyz0001112223333/app.bsky.feed.post/3k" );
        ("depth", `Int 0);
        ( "value",
          `Assoc
            [
              ("$type", `String "app.bsky.unspecced.defs#threadItemPost");
              ( "post",
                `Assoc
                  [
                    ( "uri",
                      `String
                        "at://did:plc:abc123xyz0001112223333/app.bsky.feed.post/3k"
                    );
                    ("cid", `String "bafyreihdummy");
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
                          ("text", `String "hello");
                          ("createdAt", `String "2024-01-01T00:00:00.000Z");
                        ] );
                    ("indexedAt", `String "2024-01-01T00:00:01.000Z");
                  ] );
              ("moreParents", `Bool false);
              ("moreReplies", `Int 2);
              ("opThread", `Bool true);
              ("opThreadPostIndex", `Int 1);
              ("opThreadPostCount", `Int 1);
              ("hiddenByThreadgate", `Bool false);
              ("mutedByViewer", `Bool false);
            ] );
      ]
  in
  let parsed =
    Unspecced.parse_thread_v2
      (`Assoc
        [
          ("thread", `List [ item ]);
          ("hasOtherReplies", `Bool true);
          ( "threadgate",
            `Assoc
              [
                ( "uri",
                  `String
                    "at://did:plc:abc123xyz0001112223333/app.bsky.feed.threadgate/3k"
                );
              ] );
        ])
  in
  OUnit2.assert_equal true parsed.has_other_replies;
  OUnit2.assert_equal 1 (List.length parsed.thread);
  OUnit2.assert_equal 0 (List.hd parsed.thread).depth;
  (match (List.hd parsed.thread).value with
  | `Post p ->
      OUnit2.assert_equal 2 p.more_replies;
      OUnit2.assert_equal true p.op_thread;
      OUnit2.assert_equal (Some 1) p.op_thread_post_index
  | _ -> OUnit2.assert_failure "expected threadItemPost");
  let blocked =
    Unspecced.parse_thread_item
      (`Assoc
        [
          ( "uri",
            `String "at://did:plc:abc123xyz0001112223333/app.bsky.feed.post/3m"
          );
          ("depth", `Int 1);
          ( "value",
            `Assoc
              [
                ("$type", `String "app.bsky.unspecced.defs#threadItemBlocked");
                ( "author",
                  `Assoc [ ("did", `String "did:plc:abc123xyz0001112223333") ]
                );
              ] );
        ])
  in
  (match blocked.value with
  | `Blocked b ->
      OUnit2.assert_equal (Some "did:plc:abc123xyz0001112223333") b.author_did
  | _ -> OUnit2.assert_failure "expected blocked thread item");
  let other =
    Unspecced.parse_thread_other_v2 (`Assoc [ ("thread", `List [ item ]) ])
  in
  OUnit2.assert_equal 1 (List.length other.thread)

let test_parse_discover_explore_see_more _ =
  let users =
    Unspecced.parse_suggested_users
      (`Assoc
        [
          ( "actors",
            `List
              [
                `Assoc
                  [
                    ("did", `String "did:plc:abc123xyz0001112223333");
                    ("handle", `String "alice.test");
                    ("indexedAt", `String "2024-01-01T00:00:00.000Z");
                    ("viewer", `Null);
                  ];
              ] );
          ("recIdStr", `String "disc-1");
        ])
  in
  OUnit2.assert_equal 1 (List.length users.actors);
  OUnit2.assert_equal (Some "disc-1") users.rec_id_str;
  let skel =
    Unspecced.parse_did_skeleton
      (`Assoc
        [
          ("dids", `List [ `String "did:plc:abc123xyz0001112223333" ]);
          ("recId", `String "old");
          ("recIdStr", `String "new");
        ])
  in
  OUnit2.assert_equal (Some "old") skel.rec_id;
  OUnit2.assert_equal (Some "new") skel.rec_id_str

let viewer_did = "did:plc:abc123xyz0001112223333"
let doc_uri = "at://did:plc:writer/site.standard.document/3doc"
let gallery_uri = "at://did:plc:grain/social.grain.gallery/3gal"
let bsky_post_uri = "at://did:plc:writer/app.bsky.feed.post/3post"

let article_view =
  `Assoc
    [
      ("$type", `String "app.bsky.embed.external#viewArticle");
      ("uri", `String doc_uri);
      ("title", `String "Hello");
    ]

let gallery_view =
  `Assoc
    [
      ("$type", `String "app.bsky.embed.external#viewGallery");
      ("uri", `String gallery_uri);
    ]

let strong uri cid = `Assoc [ ("uri", `String uri); ("cid", `String cid) ]

let profile_basic ?(typed = false) did handle =
  `Assoc
    ((if typed then
        [ ("$type", `String "app.bsky.actor.defs#profileViewBasic") ]
      else [])
    @ [ ("did", `String did); ("handle", `String handle) ])

let test_atmosphere_bodies _ =
  OUnit2.assert_equal [] (Unspecced.get_atmosphere_recommendations_body ());
  OUnit2.assert_equal
    [ ("viewer", viewer_did); ("limit", "10") ]
    (Unspecced.get_atmosphere_recommendations_body ~viewer:viewer_did ~limit:10
       ());
  OUnit2.assert_equal [] (Unspecced.get_atmosphere_apps_body ());
  OUnit2.assert_equal
    [ ("category", "photos") ]
    (Unspecced.get_atmosphere_apps_body ~category:"photos" ());
  OUnit2.assert_equal [] (Unspecced.get_atmosphere_explore_tab_body ());
  OUnit2.assert_equal
    [ ("langs", "en"); ("langs", "pt-BR") ]
    (Unspecced.get_atmosphere_explore_tab_body ~langs:[ "en"; "pt-BR" ] ());
  OUnit2.assert_equal [] (Unspecced.get_atmosphere_recommended_activity_body ());
  OUnit2.assert_equal
    [ ("limit", "5"); ("langs", "ja") ]
    (Unspecced.get_atmosphere_recommended_activity_body ~limit:5 ~langs:[ "ja" ]
       ());
  OUnit2.assert_equal
    [ ("uri", doc_uri) ]
    (Unspecced.get_atmosphere_record_view_body ~uri:doc_uri ());
  OUnit2.assert_equal
    [ ("uri", doc_uri); ("cid", "bafyreidoc") ]
    (Unspecced.get_atmosphere_record_view_body ~uri:doc_uri ~cid:"bafyreidoc" ());
  OUnit2.assert_equal
    (`Assoc
      [
        ( "records",
          `List
            [
              `Assoc [ ("uri", `String doc_uri); ("cid", `String "bafyreidoc") ];
              `Assoc [ ("uri", `String gallery_uri) ];
            ] );
      ])
    (Unspecced.get_atmosphere_record_views_body
       ~records:
         [
           { uri = doc_uri; cid = Some "bafyreidoc" };
           { uri = gallery_uri; cid = None };
         ]);
  OUnit2.assert_equal [] (Unspecced.get_atmosphere_timeline_body ());
  OUnit2.assert_equal
    [ ("cursor", "t1") ]
    (Unspecced.get_atmosphere_timeline_body ~cursor:"t1" ())

let test_parse_atmosphere_skeletons _ =
  let activity =
    Unspecced.parse_atmosphere_skeleton
      (`Assoc
        [
          ( "items",
            `List
              [
                `Assoc
                  [ ("uri", `String doc_uri); ("feedContext", `String "ctx-1") ];
                `Assoc [ ("uri", `String gallery_uri) ];
              ] );
          ("recIdStr", `String "rec-1");
        ])
  in
  OUnit2.assert_equal (Some "rec-1") activity.rec_id_str;
  (match activity.items with
  | [ a; b ] ->
      OUnit2.assert_equal ~printer:(fun x -> x) doc_uri a.uri;
      OUnit2.assert_equal (Some "ctx-1") a.feed_context;
      OUnit2.assert_equal None b.feed_context
  | _ -> OUnit2.assert_failure "expected two activity skeleton items");
  let articles =
    Unspecced.parse_atmosphere_skeleton ~field:"articles"
      (`Assoc
        [
          ("articles", `List [ `Assoc [ ("uri", `String doc_uri) ] ]);
          ("recIdStr", `String "rec-a");
        ])
  in
  OUnit2.assert_equal [ doc_uri ]
    (List.map
       (fun (i : Unspecced.atmosphere_skeleton_item) -> i.uri)
       articles.items);
  let galleries =
    Unspecced.parse_atmosphere_skeleton ~field:"galleries"
      (`Assoc
        [ ("galleries", `List [ `Assoc [ ("uri", `String gallery_uri) ] ]) ])
  in
  OUnit2.assert_equal 1 (List.length galleries.items);
  OUnit2.assert_equal None galleries.rec_id_str;
  let empty = Unspecced.parse_atmosphere_skeleton (`Assoc []) in
  OUnit2.assert_equal 0 (List.length empty.items)

let test_parse_atmosphere_apps_and_explore_tab _ =
  let app_profile =
    `Assoc
      [
        ("did", `String "did:plc:grain");
        ("handle", `String "grain.social");
        ( "links",
          `List
            [
              `Assoc
                [
                  ("uri", `String "at://did:plc:grain/app.bsky.actor.link/3l");
                  ("cid", `String "bafyreilink");
                  ("url", `String "https://grain.social");
                ];
            ] );
      ]
  in
  let apps =
    Unspecced.parse_atmosphere_apps
      (`Assoc
        [
          ( "apps",
            `List
              [
                `Assoc
                  [
                    ("id", `String "grain");
                    ("title", `String "Grain");
                    ("logo", `String "https://cdn.example/grain.png");
                    ("banner", `String "https://cdn.example/grain-banner.png");
                    ("url", `String "https://grain.social");
                    ("category", `String "photos");
                    ("profile", app_profile);
                  ];
                `Assoc [ ("title", `String "Bare") ];
              ] );
        ])
  in
  (match apps.apps with
  | [ grain; bare ] -> (
      OUnit2.assert_equal (Some "grain") grain.id;
      OUnit2.assert_equal (Some "https://cdn.example/grain-banner.png")
        grain.banner;
      OUnit2.assert_equal (Some "photos") grain.category;
      (match grain.profile with
      | Some p -> (
          OUnit2.assert_equal ~printer:(fun x -> x) "grain.social" p.handle;
          match p.links with
          | Some [ l ] ->
              OUnit2.assert_equal
                ~printer:(fun x -> x)
                "https://grain.social" l.url
          | _ -> OUnit2.assert_failure "expected app profile link")
      | None -> OUnit2.assert_failure "expected app profile");
      OUnit2.assert_equal None bare.id;
      match bare.profile with
      | None -> ()
      | Some _ -> OUnit2.assert_failure "expected no profile on bare app")
  | _ -> OUnit2.assert_failure "expected two app cards");
  let tab =
    Unspecced.parse_atmosphere_explore_tab
      (`Assoc
        [
          ( "announcementBanner",
            `Assoc
              [
                ("id", `String "b1");
                ("title", `String "Welcome");
                ("url", `String "https://bsky.app/atmosphere");
                ("textColor", `String "#fff");
              ] );
          ( "articles",
            `Assoc
              [
                ( "items",
                  `List
                    [
                      `Assoc
                        [
                          ("featured", `Bool false);
                          ("bskyPostRef", strong bsky_post_uri "bafyreipost");
                          ( "viewBskyPost",
                            `Assoc
                              [
                                ("uri", `String bsky_post_uri);
                                ("cid", `String "bafyreipost");
                              ] );
                          ("view", article_view);
                        ];
                    ] );
                ("recIdStr", `String "rec-art");
              ] );
          ("publications", `Assoc [ ("items", `List []) ]);
          ( "photos",
            `Assoc
              [
                ( "items",
                  `List
                    [
                      `Assoc
                        [ ("featured", `Bool false); ("view", gallery_view) ];
                    ] );
              ] );
          ("livestreams", `Assoc [ ("items", `List []) ]);
          ( "apps",
            `List
              [
                `Assoc
                  [
                    ("title", `String "Grain");
                    ("backgroundImage", `String "https://cdn.example/bg.png");
                  ];
              ] );
        ])
  in
  (match tab.announcement_banner with
  | Some b ->
      OUnit2.assert_equal (Some "Welcome") b.title;
      OUnit2.assert_equal (Some "#fff") b.text_color;
      OUnit2.assert_equal None b.image
  | None -> OUnit2.assert_failure "expected announcement banner");
  OUnit2.assert_equal (Some "rec-art") tab.articles.rec_id_str;
  (match tab.articles.items with
  | [ a ] -> (
      OUnit2.assert_equal false a.featured;
      OUnit2.assert_equal article_view a.view;
      OUnit2.assert_bool "viewBskyPost kept raw" (a.view_bsky_post <> None);
      match a.bsky_post_ref with
      | Some r -> OUnit2.assert_equal ~printer:(fun x -> x) bsky_post_uri r.uri
      | None -> OUnit2.assert_failure "expected bskyPostRef")
  | _ -> OUnit2.assert_failure "expected one article");
  (match tab.photos.items with
  | [ g ] ->
      OUnit2.assert_equal gallery_view g.view;
      OUnit2.assert_equal None g.bsky_post_ref
  | _ -> OUnit2.assert_failure "expected one gallery");
  OUnit2.assert_equal 0 (List.length tab.publications.items);
  OUnit2.assert_equal None tab.photos.rec_id_str;
  (match tab.apps with
  | [ a ] ->
      OUnit2.assert_equal (Some "https://cdn.example/bg.png") a.background_image
  | _ -> OUnit2.assert_failure "expected one explore app card");
  let minimal =
    Unspecced.parse_atmosphere_explore_tab
      (`Assoc
        [
          ("articles", `Assoc [ ("items", `List []) ]);
          ("publications", `Assoc [ ("items", `List []) ]);
          ("photos", `Assoc [ ("items", `List []) ]);
          ("livestreams", `Assoc [ ("items", `List []) ]);
          ("apps", `List []);
        ])
  in
  OUnit2.assert_bool "no banner" (minimal.announcement_banner = None);
  OUnit2.assert_equal 0 (List.length minimal.livestreams.items)

let test_parse_atmosphere_recommended_and_record_views _ =
  let rec_activity =
    Unspecced.parse_atmosphere_recommended_activity
      (`Assoc
        [
          ( "items",
            `List
              [
                `Assoc [ ("view", article_view); ("feedContext", `String "c1") ];
                `Assoc [ ("view", gallery_view) ];
              ] );
          ("recIdStr", `String "rec-2");
        ])
  in
  OUnit2.assert_equal (Some "rec-2") rec_activity.rec_id_str;
  (match rec_activity.items with
  | [ a; g ] ->
      OUnit2.assert_equal article_view a.view;
      OUnit2.assert_equal (Some "c1") a.feed_context;
      OUnit2.assert_equal None g.feed_context
  | _ -> OUnit2.assert_failure "expected two recommended items");
  let doc_record =
    `Assoc
      [
        ("$type", `String "site.standard.document"); ("title", `String "Hello");
      ]
  in
  let view =
    Unspecced.parse_atmosphere_record_view
      (`Assoc
        [
          ("view", article_view);
          ( "associatedRefs",
            `List
              [
                strong doc_uri "bafyreidoc";
                strong "at://did:plc:writer/site.standard.publication/3pub"
                  "bafyreipub";
              ] );
          ("associatedRecords", `List [ doc_record; `Assoc [] ]);
        ])
  in
  OUnit2.assert_equal (Some article_view) view.view;
  OUnit2.assert_equal 2 (List.length view.associated_refs);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "bafyreidoc" (List.hd view.associated_refs).cid;
  OUnit2.assert_equal doc_record (List.hd view.associated_records);
  let empty = Unspecced.parse_atmosphere_record_view (`Assoc []) in
  OUnit2.assert_equal None empty.view;
  OUnit2.assert_equal 0 (List.length empty.associated_refs);
  OUnit2.assert_equal 0 (List.length empty.associated_records);
  let views =
    Unspecced.parse_atmosphere_record_views
      (`Assoc
        [
          ( "views",
            `List
              [
                `Assoc
                  [
                    ("view", gallery_view);
                    ("associatedRefs", `List [ strong gallery_uri "bafyreigal" ]);
                    ("associatedRecords", `List [ `Assoc [] ]);
                  ];
                `Assoc [];
              ] );
        ])
  in
  match views.views with
  | [ v; missing ] ->
      OUnit2.assert_equal (Some gallery_view) v.view;
      OUnit2.assert_equal None missing.view
  | _ -> OUnit2.assert_failure "expected two index-aligned record views"

let timeline_nsid = "app.bsky.unspecced.getAtmosphereTimeline"
let recommend_uri = "at://did:plc:reader/site.standard.graph.recommend/3rec"

let test_parse_atmosphere_timeline _ =
  let record uri =
    `Assoc
      [
        ("uri", `String uri);
        ("cid", `String "bafyreiact");
        ("indexedAt", `String "2026-12-01T00:00:00.000Z");
      ]
  in
  let activity_item =
    `Assoc
      [
        ("$type", `String (timeline_nsid ^ "#activityItem"));
        ("record", record doc_uri);
        ("collection", `String "site.standard.document");
        ("viewerState", `Assoc [ ("subscribed", `Bool true) ]);
        ( "relatedActivity",
          `List
            [
              `Assoc
                [
                  ("collection", `String "site.standard.graph.recommend");
                  ( "activities",
                    `List
                      [
                        `Assoc
                          [
                            ("record", record recommend_uri);
                            ( "collection",
                              `String "site.standard.graph.recommend" );
                          ];
                      ] );
                  ( "actors",
                    `List [ profile_basic "did:plc:reader" "reader.test" ] );
                ];
            ] );
        ("bskyPostRef", strong bsky_post_uri "bafyreipost");
        ("view", article_view);
      ]
  in
  let json =
    `Assoc
      [
        ("cursor", `String "tl-next");
        ( "feed",
          `List
            [
              activity_item;
              `Assoc
                [
                  ("$type", `String (timeline_nsid ^ "#activityActorGroup"));
                  ("id", `String "ag-1");
                  ("collection", `String "site.standard.document");
                  ("indexedAt", `String "2026-12-01T00:00:00.000Z");
                  ("actor", `String "did:plc:writer");
                  ("item", activity_item);
                  ("uris", `List [ `String doc_uri; `String (doc_uri ^ "2") ]);
                ];
              `Assoc
                [
                  ("$type", `String (timeline_nsid ^ "#activitySubjectGroup"));
                  ("id", `String "sg-1");
                  ("collection", `String "site.standard.graph.recommend");
                  ("indexedAt", `String "2026-12-01T00:00:00.000Z");
                  ( "subject",
                    `Assoc
                      [
                        ("uri", `String doc_uri);
                        ("viewerState", `Assoc [ ("subscribed", `Bool false) ]);
                        ("view", article_view);
                      ] );
                  ( "activities",
                    `List
                      [
                        `Assoc
                          [
                            ("record", record recommend_uri);
                            ( "collection",
                              `String "site.standard.graph.recommend" );
                          ];
                        `Assoc
                          [
                            ("record", record (recommend_uri ^ "b"));
                            ( "collection",
                              `String "site.standard.graph.recommend" );
                          ];
                      ] );
                  ( "actors",
                    `List
                      [
                        profile_basic "did:plc:reader" "reader.test";
                        profile_basic "did:plc:other" "other.test";
                      ] );
                ];
              `Assoc [ ("$type", `String (timeline_nsid ^ "#futureEntry")) ];
            ] );
      ]
  in
  let tl = Unspecced.parse_atmosphere_timeline json in
  OUnit2.assert_equal (Some "tl-next") tl.cursor;
  (match tl.feed with
  | [ `Item item; `Actor_group ag; `Subject_group sg; `Unknown _ ] -> (
      OUnit2.assert_equal ~printer:(fun x -> x) doc_uri item.record.uri;
      OUnit2.assert_equal true item.viewer_state.subscribed;
      OUnit2.assert_equal (Some article_view) item.view;
      OUnit2.assert_equal None item.view_bsky_post;
      (match item.related_activity with
      | [ rg ] ->
          OUnit2.assert_equal 1 (List.length rg.activities);
          OUnit2.assert_equal
            ~printer:(fun x -> x)
            "reader.test" (List.hd rg.actors).handle
      | _ -> OUnit2.assert_failure "expected one related group");
      OUnit2.assert_equal ~printer:(fun x -> x) "ag-1" ag.id;
      OUnit2.assert_equal 2 (List.length ag.uris);
      OUnit2.assert_equal ~printer:(fun x -> x) doc_uri ag.item.record.uri;
      OUnit2.assert_equal ~printer:(fun x -> x) doc_uri sg.subject.uri;
      OUnit2.assert_equal article_view sg.subject.view;
      OUnit2.assert_equal 2 (List.length sg.activities);
      match sg.actors with
      | [ _; o ] ->
          OUnit2.assert_equal ~printer:(fun x -> x) "other.test" o.handle
      | _ -> OUnit2.assert_failure "expected two subject-group actors")
  | _ -> OUnit2.assert_failure "expected item / actor group / subject group");
  let empty =
    Unspecced.parse_atmosphere_timeline (`Assoc [ ("feed", `List []) ])
  in
  OUnit2.assert_equal None empty.cursor;
  OUnit2.assert_equal 0 (List.length empty.feed)

let test_parse_atmosphere_timeline_v2 _ =
  let nsid = "app.bsky.unspecced.getAtmosphereTimelineV2" in
  let subject =
    `Assoc
      [
        ("ref", strong doc_uri "bafyreidoc");
        ("view", article_view);
        ("bskyPostRef", strong bsky_post_uri "bafyreipost");
        ( "bskyPostView",
          `Assoc
            [ ("uri", `String bsky_post_uri); ("cid", `String "bafyreipost2") ]
        );
      ]
  in
  let json =
    `Assoc
      [
        ( "feed",
          `List
            [
              `Assoc
                [
                  ("$type", `String (nsid ^ "#activityItem"));
                  ("ref", strong doc_uri "bafyreidoc");
                  ("collection", `String "site.standard.document");
                  ("indexedAt", `String "2026-12-01T00:00:00.000Z");
                  ("actor", `String "did:plc:writer");
                  ("subject", subject);
                  ( "relatedActivity",
                    `List
                      [
                        `Assoc
                          [
                            ("ref", strong recommend_uri "bafyreirec");
                            ( "collection",
                              `String "site.standard.graph.recommend" );
                            ("indexedAt", `String "2026-12-02T00:00:00.000Z");
                            ("actor", `String "did:plc:reader");
                          ];
                      ] );
                ];
              `Assoc
                [
                  ("$type", `String (nsid ^ "#activityActorGroup"));
                  ("collection", `String "site.standard.document");
                  ("indexedAt", `String "2026-12-01T00:00:00.000Z");
                  ("actor", `String "did:plc:writer");
                  ("subjects", `List [ subject ]);
                  ( "activities",
                    `List
                      [
                        `Assoc
                          [
                            ("ref", strong doc_uri "bafyreidoc");
                            ("indexedAt", `String "2026-12-01T00:00:00.000Z");
                            ("subject", `String doc_uri);
                          ];
                        `Assoc
                          [
                            ("ref", strong (doc_uri ^ "2") "bafyreidoc2");
                            ("indexedAt", `String "2026-11-30T00:00:00.000Z");
                            ("subject", `String (doc_uri ^ "2"));
                          ];
                      ] );
                ];
              `Assoc
                [
                  ("$type", `String (nsid ^ "#activitySubjectGroup"));
                  ("collection", `String "site.standard.graph.recommend");
                  ("indexedAt", `String "2026-12-01T00:00:00.000Z");
                  ("subject", subject);
                  ( "activities",
                    `List
                      [
                        `Assoc
                          [
                            ("ref", strong recommend_uri "bafyreirec");
                            ("indexedAt", `String "2026-12-01T00:00:00.000Z");
                            ("actor", `String "did:plc:reader");
                          ];
                        `Assoc
                          [
                            ("ref", strong (recommend_uri ^ "b") "bafyreirec2");
                            ("indexedAt", `String "2026-11-30T00:00:00.000Z");
                            ("actor", `String "did:plc:other");
                          ];
                      ] );
                ];
              `Assoc [ ("$type", `String (nsid ^ "#futureEntry")) ];
            ] );
        ( "relatedViews",
          `List
            [
              profile_basic ~typed:true "did:plc:writer" "writer.test";
              `Assoc [ ("$type", `String "app.bsky.actor.defs#somethingElse") ];
            ] );
      ]
  in
  let tl = Unspecced.parse_atmosphere_timeline_v2 json in
  OUnit2.assert_equal None tl.cursor;
  (match tl.related_views with
  | [ p ] -> OUnit2.assert_equal ~printer:(fun x -> x) "writer.test" p.handle
  | _ -> OUnit2.assert_failure "expected one typed related profile");
  (match tl.feed with
  | [ `Item item; `Actor_group ag; `Subject_group sg; `Unknown _ ] -> (
      OUnit2.assert_equal ~printer:(fun x -> x) "bafyreidoc" item.ref.cid;
      OUnit2.assert_equal ~printer:(fun x -> x) "did:plc:writer" item.actor;
      OUnit2.assert_equal article_view item.subject.view;
      OUnit2.assert_bool "bskyPostView kept raw"
        (item.subject.bsky_post_view <> None);
      (match item.subject.bsky_post_ref with
      | Some r -> OUnit2.assert_equal ~printer:(fun x -> x) "bafyreipost" r.cid
      | None -> OUnit2.assert_failure "expected bskyPostRef");
      (match item.related_activity with
      | [ r ] ->
          OUnit2.assert_equal ~printer:(fun x -> x) "did:plc:reader" r.actor
      | _ -> OUnit2.assert_failure "expected one related activity");
      OUnit2.assert_equal 1 (List.length ag.subjects);
      OUnit2.assert_equal
        [ doc_uri; doc_uri ^ "2" ]
        (List.map
           (fun (a : Unspecced.atmosphere_v2_actor_group_item) -> a.subject)
           ag.activities);
      OUnit2.assert_equal ~printer:(fun x -> x) doc_uri sg.subject.ref.uri;
      match sg.activities with
      | [ _; b ] ->
          OUnit2.assert_equal ~printer:(fun x -> x) "did:plc:other" b.actor
      | _ -> OUnit2.assert_failure "expected two subject-group activities")
  | _ -> OUnit2.assert_failure "expected v2 item / actor group / subject group");
  let old_shape =
    Unspecced.parse_atmosphere_timeline_v2
      (`Assoc [ ("cursor", `String "c"); ("feed", `List []) ])
  in
  OUnit2.assert_equal (Some "c") old_shape.cursor;
  OUnit2.assert_equal 0 (List.length old_shape.related_views)

let test_popular_live _ =
  Public_live.skip_unless_public ();
  try
    with_public_timeout (fun () ->
        let gens = Unspecced.get_popular_feed_generators ~limit:3 () in
        OUnit2.assert_bool "popular feeds"
          (List.length gens.feeds > 0
          && String.length (List.hd gens.feeds).uri > 8))
  with exn ->
    Public_live.skip_on_host_error "getPopularFeedGenerators skipped: " exn

let test_get_post_thread_v2_live _ =
  Public_live.skip_unless_public ();
  try
    with_public_timeout (fun () ->
        (* searchPostsSkeleton is 501 on the public AppView; take the
           anchor from an author feed instead. *)
        let open Yojson.Safe.Util in
        let feed =
          Atproto.Client.Client.get_json "app.bsky.feed.getAuthorFeed"
            [ ("actor", "bsky.app"); ("limit", "1") ]
          |> member "feed" |> to_list
        in
        match feed with
        | [] -> skip_if true "bsky.app author feed is empty"
        | item :: _ ->
            let anchor = item |> member "post" |> member "uri" |> to_string in
            let thread =
              Unspecced.get_post_thread_v2 ~anchor ~below:2 ~branching_factor:3
                ()
            in
            OUnit2.assert_bool "anchor in thread v2"
              (List.exists
                 (fun (i : Unspecced.thread_item) -> i.uri = anchor)
                 thread.thread))
  with exn -> Public_live.skip_on_host_error "getPostThreadV2 skipped: " exn

let test_search_posts_skeleton_live _ =
  Public_live.skip_unless_public ();
  try
    with_public_timeout (fun () ->
        let page = Unspecced.search_posts_skeleton ~q:"atproto" ~limit:3 () in
        OUnit2.assert_bool "skeleton posts"
          (List.length page.posts >= 0
          &&
          match page.posts with
          | [] -> true
          | hd :: _ -> String.length hd.uri > 8))
  with exn ->
    Public_live.skip_on_host_error "searchPostsSkeleton skipped: " exn

let test_atmosphere_recommendations _ =
  OUnit2.assert_equal
    [ ("kind", "articles") ]
    (Unspecced.get_atmosphere_recommendations_of_kind_body ~kind:"articles" ());
  OUnit2.assert_equal
    [ ("kind", "galleries"); ("limit", "5"); ("langs", "ja") ]
    (Unspecced.get_atmosphere_recommendations_of_kind_body ~kind:"galleries"
       ~limit:5 ~langs:[ "ja" ] ());
  let feed = "at://did:plc:recs/app.bsky.feed.generator/articles" in
  let r =
    Unspecced.parse_atmosphere_recommended_activity
      (`Assoc
        [
          ( "items",
            `List
              [
                `Assoc
                  [ ("view", article_view); ("feedContext", `String "ctx") ];
              ] );
          ("recIdStr", `String "rec-1");
          ("feedUri", `String feed);
          ("feedDid", `String "did:web:recs.example");
        ])
  in
  OUnit2.assert_equal 1 (List.length r.items);
  OUnit2.assert_equal (Some "rec-1") r.rec_id_str;
  OUnit2.assert_equal (Some feed) r.feed_uri;
  OUnit2.assert_equal (Some "did:web:recs.example") r.feed_did;
  (* Older AppViews send no feedback destination. *)
  let old =
    Unspecced.parse_atmosphere_recommended_activity
      (`Assoc [ ("items", `List []); ("recIdStr", `String "rec-0") ])
  in
  OUnit2.assert_equal None old.feed_uri;
  OUnit2.assert_equal None old.feed_did;
  let pubs =
    Unspecced.parse_atmosphere_skeleton ~field:"publications"
      (`Assoc
        [
          ( "publications",
            `List [ `Assoc [ ("uri", `String "at://did:plc:writer/p/1") ] ] );
          ("recIdStr", `String "rec-2");
        ])
  in
  OUnit2.assert_equal
    [ "at://did:plc:writer/p/1" ]
    (List.map
       (fun (i : Unspecced.atmosphere_skeleton_item) -> i.uri)
       pubs.items);
  OUnit2.assert_equal (Some "rec-2") pubs.rec_id_str

let test_suggestion_rec_ids _ =
  let rec_id = ("recIdStr", `String "snow-1") in
  OUnit2.assert_equal (Some "snow-1")
    (Unspecced.parse_suggested_feeds (`Assoc [ ("feeds", `List []); rec_id ]))
      .rec_id_str;
  OUnit2.assert_equal (Some "snow-1")
    (Unspecced.parse_suggested_starter_packs
       (`Assoc [ ("starterPacks", `List []); rec_id ]))
      .rec_id_str;
  let skel =
    Unspecced.parse_uri_list
      (`Assoc [ ("feeds", `List [ `String "at://f" ]); rec_id ])
      "feeds"
  in
  OUnit2.assert_equal [ "at://f" ] skel.uris;
  OUnit2.assert_equal (Some "snow-1") skel.rec_id_str;
  OUnit2.assert_equal None
    (Unspecced.parse_suggested_feeds (`Assoc [ ("feeds", `List []) ]))
      .rec_id_str

let suite =
  "unspecced"
  >::: [
         "test_search_skeleton_bodies" >:: test_search_skeleton_bodies;
         "test_suggestion_thread_bodies" >:: test_suggestion_thread_bodies;
         "test_parse_skeleton_posts" >:: test_parse_skeleton_posts;
         "test_parse_trending" >:: test_parse_trending;
         "test_parse_popular" >:: test_parse_popular;
         "test_parse_tagged_and_age" >:: test_parse_tagged_and_age;
         "test_parse_trends_and_skeletons" >:: test_parse_trends_and_skeletons;
         "test_parse_thread_v2" >:: test_parse_thread_v2;
         "test_parse_discover_explore_see_more"
         >:: test_parse_discover_explore_see_more;
         "test_atmosphere_bodies" >:: test_atmosphere_bodies;
         "test_parse_atmosphere_skeletons" >:: test_parse_atmosphere_skeletons;
         "test_parse_atmosphere_apps_and_explore_tab"
         >:: test_parse_atmosphere_apps_and_explore_tab;
         "test_parse_atmosphere_recommended_and_record_views"
         >:: test_parse_atmosphere_recommended_and_record_views;
         "test_parse_atmosphere_timeline" >:: test_parse_atmosphere_timeline;
         "test_parse_atmosphere_timeline_v2"
         >:: test_parse_atmosphere_timeline_v2;
         "test_atmosphere_recommendations" >:: test_atmosphere_recommendations;
         "test_suggestion_rec_ids" >:: test_suggestion_rec_ids;
         "test_popular_live" >:: test_popular_live;
         "test_get_post_thread_v2_live" >:: test_get_post_thread_v2_live;
         "test_search_posts_skeleton_live" >:: test_search_posts_skeleton_live;
       ]

let () = run_test_tt_main suite
