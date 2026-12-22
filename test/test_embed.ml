open OUnit2
open Atproto.Embed

let test_parse_images _ =
  let json =
    `Assoc
      [
        ("$type", `String "app.bsky.embed.images");
        ( "images",
          `List
            [
              `Assoc
                [
                  ("alt", `String "cat");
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
                        ("mimeType", `String "image/jpeg");
                        ("size", `Int 12);
                      ] );
                ];
            ] );
      ]
  in
  match Embed.parse_embed json with
  | `Image e ->
      OUnit2.assert_equal 1 (List.length e.images);
      OUnit2.assert_equal ~printer:(fun x -> x) "cat" (List.hd e.images).alt
  | _ -> OUnit2.assert_failure "expected image embed"

let test_parse_video _ =
  let json =
    `Assoc
      [
        ("$type", `String "app.bsky.embed.video");
        ( "video",
          `Assoc
            [
              ("$type", `String "blob");
              ( "ref",
                `Assoc
                  [
                    ( "$link",
                      `String
                        "bafkreihdwdcefgh4dqkjv67uzcmw7ojee6xedzdetojuzjevtenxquvyku"
                    );
                  ] );
              ("mimeType", `String "video/mp4");
              ("size", `Int 99);
            ] );
        ("alt", `String "clip");
        ("aspectRatio", `Assoc [ ("width", `Int 16); ("height", `Int 9) ]);
        ("presentation", `String "gif");
      ]
  in
  match Embed.parse_embed json with
  | `Video e -> (
      OUnit2.assert_equal ~printer:(fun x -> x) "video/mp4" e.video.mime_type;
      OUnit2.assert_equal (Some "clip") e.alt;
      OUnit2.assert_equal (Some { Embed.width = 16; height = 9 }) e.aspect_ratio;
      OUnit2.assert_equal (Some Embed.video_presentation_gif) e.presentation;
      match Embed.embed_to_json (`Video e) with
      | `Assoc fields ->
          OUnit2.assert_equal
            (Some (`String "gif"))
            (List.assoc_opt "presentation" fields)
      | _ -> OUnit2.assert_failure "expected video json")
  | _ -> OUnit2.assert_failure "expected video embed"

let test_parse_video_view _ =
  let json =
    `Assoc
      [
        ("$type", `String "app.bsky.embed.video#view");
        ("cid", `String "bafyreihdummy000000000000000000000000000000000");
        ("playlist", `String "https://video.bsky.app/watch/playlist.m3u8");
        ("thumbnail", `String "https://video.bsky.app/watch/thumb.jpg");
        ("presentation", `String "default");
      ]
  in
  match Embed.parse_embed json with
  | `VideoView e ->
      OUnit2.assert_bool "playlist" (String.length e.playlist > 0);
      OUnit2.assert_equal (Some Embed.video_presentation_default) e.presentation
  | _ -> OUnit2.assert_failure "expected video view"

let test_parse_record _ =
  let json =
    `Assoc
      [
        ("$type", `String "app.bsky.embed.record");
        ( "record",
          `Assoc
            [
              ( "uri",
                `String "at://did:plc:alice/app.bsky.feed.post/3jzfcijpj2z2a" );
              ("cid", `String "bafyreihdummy000000000000000000000000000000000");
            ] );
      ]
  in
  match Embed.parse_embed json with
  | `Record e ->
      OUnit2.assert_equal
        ~printer:(fun x -> x)
        "at://did:plc:alice/app.bsky.feed.post/3jzfcijpj2z2a" e.record.uri
  | _ -> OUnit2.assert_failure "expected record embed"

let test_parse_record_with_media _ =
  let json =
    `Assoc
      [
        ("$type", `String "app.bsky.embed.recordWithMedia");
        ( "record",
          `Assoc
            [
              ("$type", `String "app.bsky.embed.record");
              ( "record",
                `Assoc
                  [
                    ( "uri",
                      `String
                        "at://did:plc:alice/app.bsky.feed.post/3jzfcijpj2z2a" );
                    ( "cid",
                      `String "bafyreihdummy000000000000000000000000000000000"
                    );
                  ] );
            ] );
        ( "media",
          `Assoc
            [
              ("$type", `String "app.bsky.embed.images");
              ( "images",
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
  match Embed.parse_embed json with
  | `RecordWithMedia e -> (
      OUnit2.assert_equal
        ~printer:(fun x -> x)
        "at://did:plc:alice/app.bsky.feed.post/3jzfcijpj2z2a"
        e.record.record.uri;
      match e.media with
      | `Image img -> OUnit2.assert_equal 1 (List.length img.images)
      | _ -> OUnit2.assert_failure "expected image media")
  | other ->
      OUnit2.assert_failure
        (match other with `Unknown _ -> "unknown" | _ -> "wrong variant")

let test_unknown_is_not_fail _ =
  match
    Embed.parse_embed (`Assoc [ ("$type", `String "app.bsky.embed.unknown") ])
  with
  | `Unknown _ -> ()
  | _ -> OUnit2.assert_failure "expected unknown embed"

let test_parse_gallery _ =
  let json =
    `Assoc
      [
        ("$type", `String "app.bsky.embed.gallery");
        ( "items",
          `List
            [
              `Assoc
                [
                  ("alt", `String "one");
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
                        ("mimeType", `String "image/jpeg");
                        ("size", `Int 12);
                      ] );
                  ( "aspectRatio",
                    `Assoc [ ("width", `Int 4); ("height", `Int 3) ] );
                ];
            ] );
      ]
  in
  match Embed.parse_embed json with
  | `Gallery e ->
      OUnit2.assert_equal 1 (List.length e.items);
      OUnit2.assert_equal ~printer:(fun x -> x) "one" (List.hd e.items).alt;
      OUnit2.assert_equal
        (Some { Embed.width = 4; height = 3 })
        (List.hd e.items).aspect_ratio
  | _ -> OUnit2.assert_failure "expected gallery embed"

let test_parse_gallery_view _ =
  let json =
    `Assoc
      [
        ("$type", `String "app.bsky.embed.gallery#view");
        ( "items",
          `List
            [
              `Assoc
                [
                  ("thumbnail", `String "https://cdn.example/thumb.jpg");
                  ("fullsize", `String "https://cdn.example/full.jpg");
                  ("alt", `String "wide");
                ];
            ] );
      ]
  in
  match Embed.parse_embed json with
  | `GalleryView e ->
      OUnit2.assert_equal ~printer:(fun x -> x) "wide" (List.hd e.items).alt
  | _ -> OUnit2.assert_failure "expected gallery view"

let test_parse_record_view _ =
  let json =
    `Assoc
      [
        ("$type", `String "app.bsky.embed.record#view");
        ( "record",
          `Assoc
            [
              ("$type", `String "app.bsky.embed.record#viewRecord");
              ( "uri",
                `String "at://did:plc:alice/app.bsky.feed.post/3jzfcijpj2z2a" );
              ("cid", `String "bafyreihdummy000000000000000000000000000000000");
              ( "author",
                `Assoc
                  [
                    ("did", `String "did:plc:alice000111222333444555666");
                    ("handle", `String "alice.test");
                  ] );
              ("value", `Assoc [ ("text", `String "quoted") ]);
              ("indexedAt", `String "2024-01-01T00:00:00.000Z");
              ("likeCount", `Int 4);
            ] );
      ]
  in
  match Embed.parse_embed json with
  | `RecordView e -> (
      match e.record with
      | `ViewRecord v ->
          OUnit2.assert_equal (Some 4) v.like_count;
          OUnit2.assert_equal (Some "alice.test") v.author_handle;
          (* Old-shape viewRecord: new optional fields stay None. *)
          OUnit2.assert_equal None v.edited_at;
          OUnit2.assert_equal None v.op_thread_post_index;
          OUnit2.assert_equal None v.op_thread_post_count
      | _ -> OUnit2.assert_failure "expected viewRecord")
  | _ -> OUnit2.assert_failure "expected record view"

let test_parse_record_view_edited _ =
  let json =
    `Assoc
      [
        ("$type", `String "app.bsky.embed.record#view");
        ( "record",
          `Assoc
            [
              ("$type", `String "app.bsky.embed.record#viewRecord");
              ( "uri",
                `String "at://did:plc:alice/app.bsky.feed.post/3jzfcijpj2z2a" );
              ("cid", `String "bafyreihdummy000000000000000000000000000000000");
              ( "author",
                `Assoc
                  [
                    ("did", `String "did:plc:alice000111222333444555666");
                    ("handle", `String "alice.test");
                  ] );
              ("value", `Assoc [ ("text", `String "quoted, edited") ]);
              ("opThreadPostIndex", `Int 2);
              ("opThreadPostCount", `Int 5);
              ("indexedAt", `String "2024-01-01T00:00:00.000Z");
              ("editedAt", `String "2026-11-01T00:00:00.000Z");
            ] );
      ]
  in
  let check (e : Embed.embed) =
    match e with
    | `RecordView { record = `ViewRecord v; _ } ->
        OUnit2.assert_equal (Some "2026-11-01T00:00:00.000Z") v.edited_at;
        OUnit2.assert_equal (Some 2) v.op_thread_post_index;
        OUnit2.assert_equal (Some 5) v.op_thread_post_count;
        OUnit2.assert_equal
          ~printer:(fun x -> x)
          "2024-01-01T00:00:00.000Z" v.indexed_at
    | _ -> OUnit2.assert_failure "expected record view with viewRecord"
  in
  let parsed = Embed.parse_embed json in
  check parsed;
  check (Embed.parse_embed (Embed.embed_to_json parsed))

let test_parse_record_view_not_found _ =
  let json =
    `Assoc
      [
        ("$type", `String "app.bsky.embed.record#view");
        ( "record",
          `Assoc
            [
              ("$type", `String "app.bsky.embed.record#viewNotFound");
              ("uri", `String "at://did:plc:alice/app.bsky.feed.post/missing");
              ("notFound", `Bool true);
            ] );
      ]
  in
  match Embed.parse_embed json with
  | `RecordView e -> (
      match e.record with
      | `ViewNotFound { uri; not_found } ->
          OUnit2.assert_bool "notFound" not_found;
          OUnit2.assert_bool "uri" (String.length uri > 8)
      | _ -> OUnit2.assert_failure "expected viewNotFound")
  | _ -> OUnit2.assert_failure "expected record view"

let test_embed_to_json_roundtrip _ =
  let json =
    `Assoc
      [
        ("$type", `String "app.bsky.embed.record");
        ( "record",
          `Assoc
            [
              ( "uri",
                `String "at://did:plc:alice/app.bsky.feed.post/3jzfcijpj2z2a" );
              ("cid", `String "bafyreihdummy000000000000000000000000000000000");
            ] );
      ]
  in
  match Embed.parse_embed json with
  | `Record e as parsed -> (
      match Embed.embed_to_json parsed with
      | `Assoc fields ->
          OUnit2.assert_equal
            ~printer:(fun x -> x)
            "app.bsky.embed.record"
            (match List.assoc "$type" fields with `String s -> s | _ -> "");
          OUnit2.assert_equal
            ~printer:(fun x -> x)
            e.record.uri
            (match
               Yojson.Safe.Util.member "record" (Embed.embed_to_json parsed)
             with
            | `Assoc _ as r -> (
                match Yojson.Safe.Util.member "uri" r with
                | `String s -> s
                | _ -> "")
            | _ -> "")
      | _ -> OUnit2.assert_failure "expected assoc")
  | _ -> OUnit2.assert_failure "expected record embed"

let test_parse_embed_external_view _ =
  let json =
    `Assoc
      [
        ( "view",
          `Assoc
            [
              ("$type", `String "app.bsky.embed.external#view");
              ( "external",
                `Assoc
                  [
                    ("uri", `String "https://atproto.com");
                    ("title", `String "AT Protocol");
                    ("description", `String "specs");
                    ("thumb", `String "https://cdn.example/t.jpg");
                    ("readingTime", `Int 8);
                    ("createdAt", `String "2024-01-01T00:00:00.000Z");
                    ( "associatedProfiles",
                      `List
                        [
                          `Assoc
                            [
                              ("did", `String "did:plc:abc123xyz0001112223333");
                              ("handle", `String "alice.test");
                            ];
                        ] );
                    ( "source",
                      `Assoc
                        [
                          ("uri", `String "https://standard.site");
                          ("title", `String "Standard");
                          ( "theme",
                            `Assoc
                              [
                                ( "backgroundRGB",
                                  `Assoc
                                    [
                                      ("r", `Int 10);
                                      ("g", `Int 20);
                                      ("b", `Int 30);
                                    ] );
                              ] );
                        ] );
                  ] );
            ] );
        ( "associatedRefs",
          `List
            [
              `Assoc
                [
                  ("uri", `String "at://did:plc:alice/site.standard.document/1");
                  ( "cid",
                    `String "bafyreihdummy000000000000000000000000000000000" );
                ];
            ] );
      ]
  in
  let v = Embed.parse_embed_external_view json in
  OUnit2.assert_equal 1 (List.length v.associated_refs);
  (* Old-shape response: no data / unverified fields. *)
  OUnit2.assert_bool "no data" (v.data = None);
  OUnit2.assert_equal 0 (List.length v.unverified_associated_refs);
  OUnit2.assert_equal 0 (List.length v.unverified_associated_records);
  match v.view with
  | Some e -> (
      OUnit2.assert_bool "no view data" (e.data = None);
      OUnit2.assert_equal ~printer:(fun x -> x) "https://atproto.com" e.ext.uri;
      OUnit2.assert_equal (Some 8) e.ext.reading_time;
      OUnit2.assert_equal 1 (List.length e.ext.associated_profiles);
      match e.ext.source with
      | Some s -> (
          OUnit2.assert_equal ~printer:(fun x -> x) "Standard" s.title;
          match s.theme with
          | Some t -> (
              match t.background_rgb with
              | Some c -> OUnit2.assert_equal 10 c.r
              | None -> OUnit2.assert_failure "expected backgroundRGB")
          | None -> OUnit2.assert_failure "expected theme")
      | None -> OUnit2.assert_failure "expected source")
  | None -> OUnit2.assert_failure "expected view"

let profile did handle =
  `Assoc [ ("did", `String did); ("handle", `String handle) ]

let strong_ref uri =
  `Assoc
    [
      ("uri", `String uri);
      ("cid", `String "bafyreihdummy000000000000000000000000000000000");
    ]

let publication_json =
  `Assoc
    [
      ("$type", `String "app.bsky.embed.external#viewArticlePublication");
      ("providerId", `String "pckt.blog");
      ("uri", `String "https://pckt.blog/alice");
      ("title", `String "Alice's Blog");
      ("description", `String "notes");
      ("logo", `String "https://cdn.example/logo.png");
      ( "theme",
        `Assoc
          [ ("background", `String "#ffffff"); ("accent", `String "#0066ff") ]
      );
      ( "viewer",
        `Assoc
          [
            ( "subscription",
              `String "at://did:plc:bob/site.standard.graph.subscription/1" );
            ("knownSubscribers", `List [ profile "did:plc:carol" "carol.test" ]);
            ("knownSubscriberCount", `Int 7);
          ] );
      ("subscriptionCount", `Int 42);
      ("subscribers", `List [ profile "did:plc:dave" "dave.test" ]);
    ]

let article_json =
  `Assoc
    [
      ("$type", `String "app.bsky.embed.external#viewArticle");
      ("providerId", `String "pckt.blog");
      ("uri", `String "https://pckt.blog/alice/post-1");
      ("title", `String "Post one");
      ("description", `String "first post");
      ("createdAt", `String "2026-10-01T00:00:00.000Z");
      ( "associatedRefs",
        `List [ strong_ref "at://did:plc:alice/site.standard.document/1" ] );
      ("associatedProfiles", `List [ profile "did:plc:alice" "alice.test" ]);
      ("image", `String "https://cdn.example/cover.jpg");
      ("publisher", publication_json);
      ("readingTime", `Int 4);
      ( "viewer",
        `Assoc
          [
            ("like", `String "at://did:plc:bob/site.standard.graph.recommend/1");
            ("knownLikers", `List [ profile "did:plc:carol" "carol.test" ]);
            ("knownLikerCount", `Int 3);
          ] );
      ("likeCount", `Int 9);
      ("likers", `List [ profile "did:plc:erin" "erin.test" ]);
    ]

let check_article (a : Embed.ext_view_article) =
  OUnit2.assert_equal (Some "pckt.blog") a.provider_id;
  OUnit2.assert_equal ~printer:(fun x -> x) "Post one" a.title;
  OUnit2.assert_equal (Some "2026-10-01T00:00:00.000Z") a.created_at;
  OUnit2.assert_equal 1 (List.length a.associated_refs);
  OUnit2.assert_equal 1 (List.length a.associated_profiles);
  OUnit2.assert_equal (Some 4) a.reading_time;
  OUnit2.assert_equal (Some 9) a.like_count;
  OUnit2.assert_equal 1 (List.length a.likers);
  (match a.viewer with
  | Some vs ->
      OUnit2.assert_equal
        (Some "at://did:plc:bob/site.standard.graph.recommend/1") vs.like;
      OUnit2.assert_equal (Some 3) vs.known_liker_count;
      OUnit2.assert_equal
        ~printer:(fun x -> x)
        "carol.test" (List.hd vs.known_likers).handle
  | None -> OUnit2.assert_failure "expected article viewer");
  match a.publisher with
  | Some p -> (
      OUnit2.assert_equal (Some "https://cdn.example/logo.png") p.logo;
      OUnit2.assert_equal (Some 42) p.subscription_count;
      OUnit2.assert_equal 1 (List.length p.subscribers);
      (match p.theme with
      | Some t ->
          OUnit2.assert_equal (Some "#ffffff") t.background;
          OUnit2.assert_equal (Some "#0066ff") t.accent;
          OUnit2.assert_equal None t.foreground
      | None -> OUnit2.assert_failure "expected publication theme");
      match p.viewer with
      | Some vs ->
          OUnit2.assert_equal (Some 7) vs.known_subscriber_count;
          OUnit2.assert_equal 1 (List.length vs.known_subscribers)
      | None -> OUnit2.assert_failure "expected publication viewer")
  | None -> OUnit2.assert_failure "expected publisher"

let external_view_with_data data =
  `Assoc
    [
      ("$type", `String "app.bsky.embed.external#view");
      ( "external",
        `Assoc
          [
            ("uri", `String "https://pckt.blog/alice/post-1");
            ("title", `String "Post one");
            ("description", `String "first post");
            ("thumb", `String "https://cdn.example/t.jpg");
          ] );
      ("data", data);
    ]

let test_parse_external_view_data_article _ =
  let json = external_view_with_data article_json in
  let check (e : Embed.embed) =
    match e with
    | `ExternalView { data = Some (`ViewArticle a); _ } -> check_article a
    | _ -> OUnit2.assert_failure "expected external view with article data"
  in
  let parsed = Embed.parse_embed json in
  check parsed;
  (* embed_to_json keeps [data] for a round-trip. *)
  check (Embed.parse_embed (Embed.embed_to_json parsed))

let test_parse_external_view_data_members _ =
  let gallery =
    `Assoc
      [
        ("$type", `String "app.bsky.embed.external#viewGallery");
        ("providerId", `String "grain.social");
        ("uri", `String "https://grain.social/alice/g1");
        ("title", `String "Trip");
        ("description", `String "photos");
        ( "items",
          `List
            [
              `Assoc
                [
                  ("$type", `String "app.bsky.embed.external#viewGalleryImage");
                  ("thumbnail", `String "https://cdn.example/1t.jpg");
                  ("fullsize", `String "https://cdn.example/1f.jpg");
                  ("alt", `String "beach");
                  ( "aspectRatio",
                    `Assoc [ ("width", `Int 4); ("height", `Int 3) ] );
                ];
              `Assoc
                [
                  ("$type", `String "app.bsky.embed.external#viewGalleryVideo");
                  ("playlist", `String "https://cdn.example/v.m3u8");
                ];
            ] );
        ("photoCount", `Int 12);
        ( "viewer",
          `Assoc
            [
              ("like", `String "at://did:plc:bob/social.grain.favorite/1");
              ("knownLikerCount", `Int 0);
            ] );
        ("likeCount", `Int 5);
      ]
  in
  (match Embed.parse_ext_view_data gallery with
  | `ViewGallery g -> (
      OUnit2.assert_equal (Some "grain.social") g.provider_id;
      OUnit2.assert_equal (Some 12) g.photo_count;
      OUnit2.assert_equal (Some 5) g.like_count;
      (match g.viewer with
      | Some vs ->
          OUnit2.assert_equal (Some "at://did:plc:bob/social.grain.favorite/1")
            vs.like;
          OUnit2.assert_equal 0 (List.length vs.known_likers)
      | None -> OUnit2.assert_failure "expected gallery viewer");
      match g.items with
      | [ `ViewGalleryImage i; `Unknown _ ] ->
          OUnit2.assert_equal
            ~printer:(fun x -> x)
            "https://cdn.example/1f.jpg" i.fullsize;
          OUnit2.assert_equal (Some "beach") i.alt;
          OUnit2.assert_equal
            (Some { Embed.width = 4; height = 3 })
            i.aspect_ratio
      | _ -> OUnit2.assert_failure "expected image then unknown gallery item")
  | _ -> OUnit2.assert_failure "expected viewGallery");
  let livestream =
    `Assoc
      [
        ("$type", `String "app.bsky.embed.external#viewLivestream");
        ("providerId", `String "stream.place");
        ("uri", `String "https://stream.place/alice.test");
        ("title", `String "Live");
        ("description", `String "coding");
        ("active", `Bool true);
        ("startedAt", `String "2026-12-01T10:00:00.000Z");
        ("lastSeenAt", `String "2026-12-01T10:05:00.000Z");
      ]
  in
  (match Embed.parse_ext_view_data livestream with
  | `ViewLivestream l ->
      OUnit2.assert_bool "active" l.active;
      OUnit2.assert_equal (Some "2026-12-01T10:00:00.000Z") l.started_at;
      OUnit2.assert_equal None l.ended_at;
      OUnit2.assert_equal (Some "2026-12-01T10:05:00.000Z") l.last_seen_at
  | _ -> OUnit2.assert_failure "expected viewLivestream");
  (match Embed.parse_ext_view_data publication_json with
  | `ViewArticlePublication p ->
      OUnit2.assert_equal ~printer:(fun x -> x) "Alice's Blog" p.title
  | _ -> OUnit2.assert_failure "expected viewArticlePublication");
  let future =
    `Assoc [ ("$type", `String "app.bsky.embed.external#viewSomethingNew") ]
  in
  match Embed.parse_ext_view_data future with
  | `Unknown j -> OUnit2.assert_equal future j
  | _ -> OUnit2.assert_failure "expected unknown data member"

let test_parse_embed_external_view_data _ =
  let json =
    `Assoc
      [
        ("data", article_json);
        ( "associatedRefs",
          `List [ strong_ref "at://did:plc:alice/site.standard.document/1" ] );
        ( "associatedRecords",
          `List [ `Assoc [ ("$type", `String "site.standard.document") ] ] );
      ]
  in
  let v = Embed.parse_embed_external_view json in
  OUnit2.assert_bool "no legacy view" (v.view = None);
  OUnit2.assert_equal 1 (List.length v.associated_refs);
  OUnit2.assert_equal 1 (List.length v.associated_records);
  OUnit2.assert_equal 0 (List.length v.unverified_associated_refs);
  (match v.data with
  | Some (`ViewArticle a) -> check_article a
  | _ -> OUnit2.assert_failure "expected article data");
  (* Validation failed: only the unverified lists come back. *)
  let failed =
    Embed.parse_embed_external_view
      (`Assoc
        [
          ( "unverifiedAssociatedRefs",
            `List [ strong_ref "at://did:plc:mallory/site.standard.document/1" ]
          );
          ( "unverifiedAssociatedRecords",
            `List [ `Assoc [ ("$type", `String "site.standard.document") ] ] );
          ( "validationErrors",
            `List
              [
                `Assoc
                  [
                    ("code", `String "UrlMismatch");
                    ("message", `String "Different host");
                  ];
              ] );
        ])
  in
  OUnit2.assert_equal
    [
      ({ code = "UrlMismatch"; message = "Different host" }
        : Embed.embed_validation_error);
    ]
    failed.validation_errors;
  OUnit2.assert_equal [] v.validation_errors;
  OUnit2.assert_bool "no data" (failed.data = None);
  OUnit2.assert_equal 0 (List.length failed.associated_refs);
  OUnit2.assert_equal 1 (List.length failed.unverified_associated_refs);
  OUnit2.assert_equal 1 (List.length failed.unverified_associated_records);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "at://did:plc:mallory/site.standard.document/1"
    (List.hd failed.unverified_associated_refs).uri

let test_get_embed_external_view_body _ =
  let url = "https://pckt.blog/alice/post-1" in
  let doc = "at://did:plc:alice/site.standard.document/1" in
  OUnit2.assert_equal
    [ ("url", url) ]
    (Embed.get_embed_external_view_body ~url ());
  OUnit2.assert_equal
    [ ("url", url); ("canonicalUri", doc) ]
    (Embed.get_embed_external_view_body ~url ~canonical_uri:doc ());
  OUnit2.assert_equal
    [ ("url", url); ("uris", doc); ("uris", "at://x") ]
    (Embed.get_embed_external_view_body ~url ~uris:[ doc; "at://x" ] ());
  OUnit2.assert_equal
    [ ("url", url); ("canonicalUri", doc); ("uris", doc) ]
    (Embed.get_embed_external_view_body ~url ~canonical_uri:doc ~uris:[ doc ] ())

let test_parse_external_associated_refs _ =
  let json =
    `Assoc
      [
        ("$type", `String "app.bsky.embed.external");
        ( "external",
          `Assoc
            [
              ("uri", `String "https://atproto.com");
              ("title", `String "AT Protocol");
              ("description", `String "specs");
              ( "thumb",
                `Assoc
                  [
                    ("$type", `String "blob");
                    ( "ref",
                      `Assoc
                        [
                          ( "$link",
                            `String
                              "bafyimage0000000000000000000000000000000000" );
                        ] );
                    ("mimeType", `String "image/jpeg");
                    ("size", `Int 12);
                  ] );
              ( "associatedRefs",
                `List
                  [
                    `Assoc
                      [
                        ( "uri",
                          `String "at://did:plc:alice/site.standard.document/1"
                        );
                        ("cid", `String "bafyreihdummy000000000000000000000");
                      ];
                  ] );
            ] );
      ]
  in
  match Embed.parse_embed json with
  | `External e ->
      OUnit2.assert_equal 1 (List.length e.ext.associated_refs);
      OUnit2.assert_equal
        ~printer:(fun x -> x)
        "at://did:plc:alice/site.standard.document/1"
        (List.hd e.ext.associated_refs).uri
  | _ -> OUnit2.assert_failure "expected external embed"

let test_join_link_embed _ =
  let built = Embed.join_link ~code:"abc123xyz" () in
  (match built with
  | `JoinLink e -> OUnit2.assert_equal ~printer:(fun x -> x) "abc123xyz" e.code
  | _ -> OUnit2.assert_failure "expected join link builder");
  match Embed.parse_embed (Embed.embed_to_json built) with
  | `JoinLink e -> OUnit2.assert_equal ~printer:(fun x -> x) "abc123xyz" e.code
  | _ -> OUnit2.assert_failure "expected join link parse"

let test_images_of_blobs _ =
  let e =
    Embed.images
      [
        Embed.image_of_blob ~alt:"a cat" ~cid:"bafkreiexample"
          ~mime_type:"image/png" ~size:42 ();
      ]
  in
  let j = Embed.embed_to_json e in
  let open Yojson.Safe.Util in
  assert_equal ~printer:Fun.id "app.bsky.embed.images"
    (j |> member "$type" |> to_string);
  let img = j |> member "images" |> index 0 in
  assert_equal ~printer:Fun.id "a cat" (img |> member "alt" |> to_string);
  let blob = img |> member "image" in
  assert_equal ~printer:Fun.id "blob" (blob |> member "$type" |> to_string);
  assert_equal ~printer:Fun.id "bafkreiexample"
    (blob |> member "ref" |> member "$link" |> to_string);
  assert_equal ~printer:Fun.id "image/png"
    (blob |> member "mimeType" |> to_string);
  assert_equal ~printer:string_of_int 42 (blob |> member "size" |> to_int)

let suite =
  "embed"
  >::: [
         "test_parse_images" >:: test_parse_images;
         "test_images_of_blobs" >:: test_images_of_blobs;
         "test_parse_video" >:: test_parse_video;
         "test_parse_video_view" >:: test_parse_video_view;
         "test_parse_record" >:: test_parse_record;
         "test_parse_record_with_media" >:: test_parse_record_with_media;
         "test_unknown_is_not_fail" >:: test_unknown_is_not_fail;
         "test_parse_gallery" >:: test_parse_gallery;
         "test_parse_gallery_view" >:: test_parse_gallery_view;
         "test_parse_record_view" >:: test_parse_record_view;
         "test_parse_record_view_edited" >:: test_parse_record_view_edited;
         "test_parse_record_view_not_found" >:: test_parse_record_view_not_found;
         "test_embed_to_json_roundtrip" >:: test_embed_to_json_roundtrip;
         "test_parse_embed_external_view" >:: test_parse_embed_external_view;
         "test_parse_external_view_data_article"
         >:: test_parse_external_view_data_article;
         "test_parse_external_view_data_members"
         >:: test_parse_external_view_data_members;
         "test_parse_embed_external_view_data"
         >:: test_parse_embed_external_view_data;
         "test_get_embed_external_view_body"
         >:: test_get_embed_external_view_body;
         "test_parse_external_associated_refs"
         >:: test_parse_external_associated_refs;
         "test_join_link_embed" >:: test_join_link_embed;
       ]

let () = run_test_tt_main suite
