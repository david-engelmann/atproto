open OUnit2
open Atproto.Session
open Atproto.Auth
open Atproto.Actor

let create_test_session _ =
  let username, password = Auth.username_and_password_from_env in
  Session.create_session username password

let test_parse_banner _ =
  let json banner =
    `Assoc
      ([
         ("did", `String "did:plc:abc123xyz0001112223333");
         ("handle", `String "alice.test");
         ("viewer", `Assoc []);
       ]
      @ banner)
  in
  let url = "https://cdn.example/banner.jpg" in
  let with_banner = json [ ("banner", `String url) ] in
  OUnit2.assert_equal (Some url) (Actor.parse_short_profile with_banner).banner;
  OUnit2.assert_equal (Some url)
    (Actor.parse_short_profile_without_description with_banner).banner;
  OUnit2.assert_equal None (Actor.parse_short_profile (json [])).banner

let test_actor_query_bodies _ =
  OUnit2.assert_equal
    [ ("actor", "alice.test") ]
    (Actor.get_profile_body ~actor:"alice.test");
  OUnit2.assert_equal
    [ ("actors", "alice.test"); ("actors", "bob.test") ]
    (Actor.get_profiles_body [ "alice.test"; "bob.test" ]);
  OUnit2.assert_equal [ ("limit", "5") ] (Actor.get_suggestions_body ~limit:5);
  OUnit2.assert_equal
    [ ("q", "david-engelmann"); ("limit", "1") ]
    (Actor.search_actors_body ~q:"david-engelmann" ~limit:1)

let test_get_profile _ =
  skip_if
    (not Auth.has_live_credentials)
    "ATP_AUTH not configured; live Bluesky test skipped";
  let test_session = create_test_session () |> Session.refresh_session_auth in
  let profile = Actor.get_profile test_session "david-engelmann.bsky.social" in
  match profile with
  | { handle; _ } -> OUnit2.assert_equal "david-engelmann.bsky.social" handle

let test_get_profiles _ =
  skip_if
    (not Auth.has_live_credentials)
    "ATP_AUTH not configured; live Bluesky test skipped";
  let test_session = create_test_session () |> Session.refresh_session_auth in
  let profiles =
    Actor.get_profiles test_session
      [ "david-engelmann.bsky.social"; "jay.bsky.team" ]
  in
  OUnit2.assert_equal ~printer:string_of_int (List.length profiles) 2

let test_get_suggestions _ =
  skip_if
    (not Auth.has_live_credentials)
    "ATP_AUTH not configured; live Bluesky test skipped";
  let test_session = create_test_session () |> Session.refresh_session_auth in
  let suggestions = Actor.get_suggestions test_session 5 in
  let n = List.length suggestions in
  (* The limit is an upper bound. *)
  OUnit2.assert_bool (string_of_int n) (n > 0 && n <= 5)

let test_search_actors _ =
  skip_if
    (not Auth.has_live_credentials)
    "ATP_AUTH not configured; live Bluesky test skipped";
  let test_session = create_test_session () |> Session.refresh_session_auth in
  let profiles = Actor.search_actors test_session "david-engelmann" 1 in
  match profiles with
  | [] -> OUnit2.assert_equal "blah" ""
  | hd :: _ -> (
      match hd with
      | { handle; _ } ->
          OUnit2.assert_equal "david-engelmann.bsky.social" handle)

let test_search_actors_typeahead _ =
  skip_if
    (not Auth.has_live_credentials)
    "ATP_AUTH not configured; live Bluesky test skipped";
  let test_session = create_test_session () |> Session.refresh_session_auth in
  let profiles =
    Actor.search_actors_typeahead test_session "david-engelmann" 1
  in
  match profiles with
  | [] -> OUnit2.assert_equal "blah" ""
  | hd :: _ -> (
      match hd with
      | { handle; _ } ->
          OUnit2.assert_equal "david-engelmann.bsky.social" handle)

let test_parse_preferences _ =
  let json =
    `Assoc
      [
        ( "preferences",
          `List
            [
              `Assoc
                [
                  ("$type", `String "app.bsky.actor.defs#adultContentPref");
                  ("enabled", `Bool false);
                ];
              `Assoc
                [
                  ("$type", `String "app.bsky.actor.defs#savedFeedsPrefV2");
                  ("items", `List []);
                ];
              `Assoc
                [
                  ("$type", `String "app.bsky.actor.defs#savedFeedsPref");
                  ( "pinned",
                    `List
                      [
                        `String
                          "at://did:plc:z72i7hdynmk6r22z27h6tvur/app.bsky.feed.generator/whats-hot";
                      ] );
                  ("saved", `List []);
                  ("timelineIndex", `Int 0);
                ];
              `Assoc
                [
                  ("$type", `String "app.bsky.actor.defs#personalDetailsPref");
                  ("birthDate", `String "2000-01-01T00:00:00.000Z");
                ];
              `Assoc
                [
                  ("$type", `String "app.bsky.actor.defs#declaredAgePref");
                  ("isOverAge18", `Bool true);
                ];
              `Assoc
                [
                  ("$type", `String "app.bsky.actor.defs#feedViewPref");
                  ("feed", `String "home");
                  ("hideReplies", `Bool true);
                ];
              `Assoc
                [
                  ("$type", `String "app.bsky.actor.defs#threadViewPref");
                  ("sort", `String "hotness");
                ];
              `Assoc
                [
                  ("$type", `String "app.bsky.actor.defs#mutedWordsPref");
                  ( "items",
                    `List
                      [
                        `Assoc
                          [
                            ("value", `String "spam");
                            ("targets", `List [ `String "content" ]);
                          ];
                      ] );
                ];
              `Assoc
                [
                  ("$type", `String "app.bsky.actor.defs#bskyAppStatePref");
                  ("isBetaUser", `Bool true);
                  ( "nuxs",
                    `List
                      [
                        `Assoc
                          [
                            ("id", `String "welcome"); ("completed", `Bool true);
                          ];
                      ] );
                ];
              `Assoc
                [
                  ("$type", `String "app.bsky.actor.defs#labelersPref");
                  ( "labelers",
                    `List
                      [
                        `Assoc
                          [
                            ("did", `String "did:plc:ar7c4by46qjdydhdevvrndac");
                          ];
                      ] );
                ];
              `Assoc
                [
                  ( "$type",
                    `String "app.bsky.actor.defs#postInteractionSettingsPref" );
                  ( "threadgateAllowRules",
                    `List
                      [
                        `Assoc
                          [
                            ( "$type",
                              `String "app.bsky.feed.threadgate#mentionRule" );
                          ];
                      ] );
                  ( "postgateEmbeddingRules",
                    `List
                      [
                        `Assoc
                          [
                            ( "$type",
                              `String "app.bsky.feed.postgate#disableRule" );
                          ];
                      ] );
                ];
              `Assoc
                [
                  ("$type", `String "app.bsky.actor.defs#verificationPrefs");
                  ("hideBadges", `Bool true);
                ];
              `Assoc
                [
                  ("$type", `String "app.bsky.actor.defs#liveEventPreferences");
                  ("hiddenFeedIds", `List [ `String "live-1" ]);
                  ("hideAllFeeds", `Bool false);
                ];
            ] );
      ]
  in
  let prefs = Actor.parse_preferences json in
  OUnit2.assert_equal 13 (List.length prefs.preferences);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "app.bsky.actor.defs#adultContentPref" (List.hd prefs.preferences).type_;
  (match (List.hd prefs.preferences).kind with
  | `Adult_content a -> OUnit2.assert_equal false a.enabled
  | _ -> OUnit2.assert_failure "expected adultContentPref");
  (match (List.nth prefs.preferences 1).kind with
  | `Saved_feeds_v2 s -> OUnit2.assert_equal 0 (List.length s.items)
  | _ -> OUnit2.assert_failure "expected savedFeedsPrefV2");
  (match (List.nth prefs.preferences 2).kind with
  | `Saved_feeds s -> OUnit2.assert_equal (Some 0) s.timeline_index
  | _ -> OUnit2.assert_failure "expected savedFeedsPref");
  (match (List.nth prefs.preferences 3).kind with
  | `Personal_details p ->
      OUnit2.assert_equal (Some "2000-01-01T00:00:00.000Z") p.birth_date
  | _ -> OUnit2.assert_failure "expected personalDetailsPref");
  (match (List.nth prefs.preferences 4).kind with
  | `Declared_age d -> OUnit2.assert_equal (Some true) d.is_over_age_18
  | _ -> OUnit2.assert_failure "expected declaredAgePref");
  (match (List.nth prefs.preferences 5).kind with
  | `Feed_view f -> OUnit2.assert_equal (Some true) f.hide_replies
  | _ -> OUnit2.assert_failure "expected feedViewPref");
  (match (List.nth prefs.preferences 6).kind with
  | `Thread_view t -> OUnit2.assert_equal (Some "hotness") t.sort
  | _ -> OUnit2.assert_failure "expected threadViewPref");
  (match (List.nth prefs.preferences 7).kind with
  | `Muted_words m ->
      OUnit2.assert_equal ~printer:(fun x -> x) "spam" (List.hd m.items).value
  | _ -> OUnit2.assert_failure "expected mutedWordsPref");
  (match (List.nth prefs.preferences 8).kind with
  | `Bsky_app_state s ->
      OUnit2.assert_equal (Some true) s.is_beta_user;
      OUnit2.assert_equal 1 (List.length s.nuxs)
  | _ -> OUnit2.assert_failure "expected bskyAppStatePref");
  (match (List.nth prefs.preferences 9).kind with
  | `Labelers l -> OUnit2.assert_equal 1 (List.length l.labelers)
  | _ -> OUnit2.assert_failure "expected labelersPref");
  (match (List.nth prefs.preferences 10).kind with
  | `Post_interaction p -> (
      match p.threadgate_allow_rules with
      | Some (`Mention :: _) -> ()
      | _ -> OUnit2.assert_failure "expected mention rule")
  | _ -> OUnit2.assert_failure "expected postInteractionSettingsPref");
  (match (List.nth prefs.preferences 11).kind with
  | `Verification v -> OUnit2.assert_equal true v.hide_badges
  | _ -> OUnit2.assert_failure "expected verificationPrefs");
  match (List.nth prefs.preferences 12).kind with
  | `Live_event e -> OUnit2.assert_equal [ "live-1" ] e.hidden_feed_ids
  | _ -> OUnit2.assert_failure "expected liveEventPreferences"

let test_parse_interests_pref_updated_at _ =
  let with_ts =
    Actor.parse_preferences
      (`Assoc
        [
          ( "preferences",
            `List
              [
                `Assoc
                  [
                    ("$type", `String "app.bsky.actor.defs#interestsPref");
                    ("tags", `List [ `String "foo" ]);
                    ("updatedAt", `String "2026-09-03T18:02:59.000Z");
                  ];
              ] );
        ])
  in
  (match (List.hd with_ts.preferences).kind with
  | `Interests i ->
      OUnit2.assert_equal [ "foo" ] i.tags;
      OUnit2.assert_equal (Some "2026-09-03T18:02:59.000Z") i.updated_at
  | _ -> OUnit2.assert_failure "expected interestsPref with updatedAt");
  let without_ts =
    Actor.parse_preferences
      (`Assoc
        [
          ( "preferences",
            `List
              [
                `Assoc
                  [
                    ("$type", `String "app.bsky.actor.defs#interestsPref");
                    ("tags", `List [ `String "bar" ]);
                  ];
              ] );
        ])
  in
  match (List.hd without_ts.preferences).kind with
  | `Interests i ->
      OUnit2.assert_equal [ "bar" ] i.tags;
      OUnit2.assert_equal None i.updated_at
  | _ -> OUnit2.assert_failure "expected interestsPref without updatedAt"

let json_has_field name json =
  match json with
  | `Assoc fields -> List.exists (fun (k, _) -> k = name) fields
  | _ -> false

let test_encode_interests_pref_updated_at _ =
  let type_ = "app.bsky.actor.defs#interestsPref" in
  let with_ts =
    Actor.preference_kind_to_json ~type_
      (`Interests
        { tags = [ "foo" ]; updated_at = Some "2026-09-03T18:02:59.000Z" })
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    type_
    (match Yojson.Safe.Util.member "$type" with_ts with
    | `String s -> s
    | _ -> "");
  (match Yojson.Safe.Util.member "tags" with_ts with
  | `List [ `String "foo" ] -> ()
  | _ -> OUnit2.assert_failure "expected tags [foo]");
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "2026-09-03T18:02:59.000Z"
    (match Yojson.Safe.Util.member "updatedAt" with_ts with
    | `String s -> s
    | _ -> "");
  let without_ts =
    Actor.preference_kind_to_json ~type_
      (`Interests { tags = [ "bar" ]; updated_at = None })
  in
  (match Yojson.Safe.Util.member "tags" without_ts with
  | `List [ `String "bar" ] -> ()
  | _ -> OUnit2.assert_failure "expected tags [bar]");
  OUnit2.assert_bool "updatedAt omitted when None"
    (not (json_has_field "updatedAt" without_ts))

let test_roundtrip_interests_pref _ =
  let json =
    `Assoc
      [
        ( "preferences",
          `List
            [
              `Assoc
                [
                  ("$type", `String "app.bsky.actor.defs#interestsPref");
                  ("tags", `List [ `String "ocaml"; `String "atproto" ]);
                  ("updatedAt", `String "2026-09-03T18:02:59.000Z");
                ];
            ] );
      ]
  in
  let parsed = Actor.parse_preferences json in
  let encoded = Actor.preferences_to_json parsed in
  let reparsed = Actor.parse_preferences encoded in
  OUnit2.assert_equal 1 (List.length reparsed.preferences);
  (match (List.hd reparsed.preferences).kind with
  | `Interests i ->
      OUnit2.assert_equal [ "ocaml"; "atproto" ] i.tags;
      OUnit2.assert_equal (Some "2026-09-03T18:02:59.000Z") i.updated_at
  | _ -> OUnit2.assert_failure "expected interestsPref after encode");
  let without =
    Actor.parse_preferences
      (`Assoc
        [
          ( "preferences",
            `List
              [
                `Assoc
                  [
                    ("$type", `String "app.bsky.actor.defs#interestsPref");
                    ("tags", `List [ `String "bar" ]);
                  ];
              ] );
        ])
  in
  let reparsed_without =
    Actor.parse_preferences (Actor.preferences_to_json without)
  in
  match (List.hd reparsed_without.preferences).kind with
  | `Interests i ->
      OUnit2.assert_equal [ "bar" ] i.tags;
      OUnit2.assert_equal None i.updated_at
  | _ -> OUnit2.assert_failure "expected interestsPref without updatedAt"

let test_preference_to_json_other_uses_original _ =
  let original =
    `Assoc
      [
        ("$type", `String "app.bsky.actor.defs#futurePref");
        ("extra", `String "keep");
      ]
  in
  let encoded =
    Actor.preference_to_json
      { type_ = "app.bsky.actor.defs#futurePref"; kind = `Other; original }
  in
  OUnit2.assert_equal original encoded;
  let body = Actor.put_preferences_typed_body { preferences = [] } in
  (match body with
  | `Assoc [ ("preferences", `List []) ] -> ()
  | _ -> OUnit2.assert_failure "expected empty typed putPreferences body");
  let raw = Actor.put_preferences_body [ original ] in
  match raw with
  | `Assoc [ ("preferences", `List [ item ]) ] ->
      OUnit2.assert_equal original item
  | _ -> OUnit2.assert_failure "expected raw put_preferences_body unchanged"

let test_parse_profile_and_scoped_mute_viewer _ =
  let json =
    `Assoc
      [
        ("did", `String "did:plc:abc123xyz0001112223333");
        ("handle", `String "alice.test");
        ("displayName", `String "Alice");
        ("pronouns", `String "she/her");
        ("website", `String "https://alice.test");
        ("createdAt", `String "2024-01-01T00:00:00.000Z");
        ( "pinnedPost",
          `Assoc
            [
              ( "uri",
                `String
                  "at://did:plc:abc123xyz0001112223333/app.bsky.feed.post/3k" );
              ("cid", `String "bafyreiabc");
            ] );
        ( "joinedViaStarterPack",
          `Assoc
            [
              ( "uri",
                `String
                  "at://did:plc:abc123xyz0001112223333/app.bsky.graph.starterpack/3k"
              );
              ("cid", `String "bafyreipack");
            ] );
        ( "associated",
          `Assoc
            [
              ("lists", `Int 2);
              ("labeler", `Bool true);
              ( "chat",
                `Assoc
                  [
                    ("allowIncoming", `String "following");
                    ("allowGroupInvites", `String "none");
                  ] );
              ( "germ",
                `Assoc
                  [
                    ("showButtonTo", `String "everyone");
                    ("messageMeUrl", `String "https://germ.example/alice");
                  ] );
              ( "activitySubscription",
                `Assoc [ ("allowSubscriptions", `String "followers") ] );
            ] );
        ( "verification",
          `Assoc
            [
              ("verifiedStatus", `String "valid");
              ("trustedVerifierStatus", `String "none");
              ( "verifications",
                `List
                  [
                    `Assoc
                      [
                        ("issuer", `String "did:plc:verifier000111222333444");
                        ( "uri",
                          `String
                            "at://did:plc:verifier/app.bsky.graph.verification/1"
                        );
                        ("isValid", `Bool true);
                        ("createdAt", `String "2024-02-01T00:00:00.000Z");
                      ];
                  ] );
            ] );
        ( "status",
          `Assoc
            [
              ("status", `String "app.bsky.actor.status#live");
              ("isActive", `Bool true);
            ] );
        ( "viewer",
          `Assoc
            [
              ("muted", `Bool false);
              ("mutedOnlyReposts", `Bool true);
              ("mutedOnlyQuoteposts", `Bool false);
              ("blockedBy", `Bool false);
              ("blocking", `String "at://did:plc:me/app.bsky.graph.block/1");
              ( "knownFollowers",
                `Assoc
                  [
                    ("count", `Int 3);
                    ( "followers",
                      `List
                        [
                          `Assoc
                            [
                              ("did", `String "did:plc:abc123xyz0001112223333");
                              ("handle", `String "bob.test");
                            ];
                        ] );
                  ] );
              ( "activitySubscription",
                `Assoc [ ("post", `Bool true); ("reply", `Bool false) ] );
            ] );
      ]
  in
  let profile = Actor.parse_profile json in
  OUnit2.assert_equal (Some "she/her") profile.pronouns;
  OUnit2.assert_equal (Some "https://alice.test") profile.website;
  OUnit2.assert_equal
    (Some "at://did:plc:abc123xyz0001112223333/app.bsky.feed.post/3k")
    profile.pinned_post_uri;
  OUnit2.assert_equal
    (Some "at://did:plc:abc123xyz0001112223333/app.bsky.graph.starterpack/3k")
    profile.joined_via_starter_pack_uri;
  (match profile.associated with
  | Some assoc -> (
      OUnit2.assert_equal (Some 2) assoc.lists;
      OUnit2.assert_equal (Some true) assoc.labeler;
      (match assoc.germ with
      | Some g ->
          OUnit2.assert_equal ~printer:(fun x -> x) "everyone" g.show_button_to
      | None -> OUnit2.assert_failure "expected associated.germ");
      match assoc.chat with
      | Some c ->
          OUnit2.assert_equal ~printer:(fun x -> x) "following" c.allow_incoming
      | None -> OUnit2.assert_failure "expected associated.chat")
  | None -> OUnit2.assert_failure "expected associated");
  (match profile.verification with
  | Some v ->
      OUnit2.assert_equal ~printer:(fun x -> x) "valid" v.verified_status;
      OUnit2.assert_equal 1 (List.length v.verifications)
  | None -> OUnit2.assert_failure "expected verification");
  (match profile.status with
  | Some s -> OUnit2.assert_equal (Some true) s.is_active
  | None -> OUnit2.assert_failure "expected status");
  OUnit2.assert_equal false profile.viewer.muted;
  OUnit2.assert_equal (Some true) profile.viewer.muted_only_reposts;
  OUnit2.assert_equal (Some false) profile.viewer.muted_only_quoteposts;
  (match profile.viewer.known_followers with
  | Some kf ->
      OUnit2.assert_equal 3 kf.count;
      OUnit2.assert_equal
        ~printer:(fun x -> x)
        "bob.test" (List.hd kf.followers).handle
  | None -> OUnit2.assert_failure "expected knownFollowers");
  match profile.viewer.activity_subscription with
  | Some a ->
      OUnit2.assert_equal true a.post;
      OUnit2.assert_equal false a.reply
  | None -> OUnit2.assert_failure "expected viewer activitySubscription"

let test_parse_profile_links _ =
  let base =
    [
      ("did", `String "did:plc:abc123xyz0001112223333");
      ("handle", `String "alice.test");
      ("website", `String "https://alice.test");
    ]
  in
  let link_uri = "at://did:plc:abc123xyz0001112223333/app.bsky.actor.link/3l" in
  let current =
    Actor.parse_profile
      (`Assoc
        (base
        @ [
            ( "links",
              `List
                [
                  `Assoc
                    [
                      ("uri", `String link_uri);
                      ("cid", `String "bafyreilink");
                      ("url", `String "https://alice.example/blog");
                      ("title", `String "Blog");
                      ("icon", `String "https://cdn.example/icon.png");
                      ( "labels",
                        `List
                          [
                            `Assoc
                              [
                                ("src", `String "did:plc:abc123xyz0001112223333");
                                ("uri", `String link_uri);
                                ("val", `String "spam");
                                ("cts", `String "2026-01-01T00:00:00.000Z");
                              ];
                          ] );
                    ];
                  `Assoc
                    [
                      ( "uri",
                        `String
                          "at://did:plc:abc123xyz0001112223333/app.bsky.actor.link/3m"
                      );
                      ("cid", `String "bafyreilink2");
                      ("url", `String "https://alice.example/shop");
                    ];
                ] );
          ]))
  in
  (match current.links with
  | Some [ first; second ] ->
      OUnit2.assert_equal ~printer:(fun x -> x) link_uri first.uri;
      OUnit2.assert_equal ~printer:(fun x -> x) "bafyreilink" first.cid;
      OUnit2.assert_equal
        ~printer:(fun x -> x)
        "https://alice.example/blog" first.url;
      OUnit2.assert_equal (Some "Blog") first.title;
      OUnit2.assert_equal (Some "https://cdn.example/icon.png") first.icon;
      OUnit2.assert_equal (Some [ "spam" ]) first.labels;
      OUnit2.assert_equal None second.title;
      OUnit2.assert_equal None second.icon;
      OUnit2.assert_equal None second.labels
  | _ -> OUnit2.assert_failure "expected two profile links in order");
  OUnit2.assert_equal (Some "https://alice.test") current.website;
  let old = Actor.parse_profile (`Assoc base) in
  OUnit2.assert_equal None old.links;
  let empty = Actor.parse_profile (`Assoc (base @ [ ("links", `List []) ])) in
  OUnit2.assert_equal (Some []) empty.links

let test_bsky_app_state_hide_post_view_counts _ =
  let type_ = "app.bsky.actor.defs#bskyAppStatePref" in
  let parse fields =
    match
      (Actor.parse_preferences
         (`Assoc
           [
             ( "preferences",
               `List [ `Assoc (("$type", `String type_) :: fields) ] );
           ]))
        .preferences
    with
    | [ p ] -> p
    | _ -> OUnit2.assert_failure "expected one preference"
  in
  let current = parse [ ("hidePostViewCounts", `Bool true) ] in
  (match current.kind with
  | `Bsky_app_state s -> OUnit2.assert_equal (Some true) s.hide_post_view_counts
  | _ -> OUnit2.assert_failure "expected bskyAppStatePref");
  let old = parse [ ("isBetaUser", `Bool false) ] in
  (match old.kind with
  | `Bsky_app_state s ->
      OUnit2.assert_equal None s.hide_post_view_counts;
      OUnit2.assert_equal (Some false) s.is_beta_user
  | _ -> OUnit2.assert_failure "expected old-shape bskyAppStatePref");
  let encoded = Actor.preference_to_json current in
  OUnit2.assert_equal (`Bool true)
    (Yojson.Safe.Util.member "hidePostViewCounts" encoded);
  OUnit2.assert_bool "hidePostViewCounts omitted when None"
    (not (json_has_field "hidePostViewCounts" (Actor.preference_to_json old)));
  let reparsed =
    Actor.parse_preferences
      (Actor.preferences_to_json { preferences = [ current ] })
  in
  match (List.hd reparsed.preferences).kind with
  | `Bsky_app_state s -> OUnit2.assert_equal (Some true) s.hide_post_view_counts
  | _ -> OUnit2.assert_failure "expected bskyAppStatePref after round trip"

let test_get_preferences_auth_skipped _ =
  skip_if
    (not Auth.has_live_credentials)
    "ATP_AUTH not configured; live Bluesky test skipped";
  let test_session = create_test_session () |> Session.refresh_session_auth in
  let prefs = Actor.get_preferences test_session in
  OUnit2.assert_bool "preferences parsed" (List.length prefs.preferences >= 0)

let suite =
  "suite"
  >::: [
         "test_parse_banner" >:: test_parse_banner;
         "test_actor_query_bodies" >:: test_actor_query_bodies;
         "test_get_profile" >:: test_get_profile;
         "test_get_profiles" >:: test_get_profiles;
         "test_get_suggestions" >:: test_get_suggestions;
         "test_search_actors" >:: test_search_actors;
         "test_search_actors_typeahead" >:: test_search_actors_typeahead;
         "test_parse_preferences" >:: test_parse_preferences;
         "test_parse_interests_pref_updated_at"
         >:: test_parse_interests_pref_updated_at;
         "test_encode_interests_pref_updated_at"
         >:: test_encode_interests_pref_updated_at;
         "test_roundtrip_interests_pref" >:: test_roundtrip_interests_pref;
         "test_preference_to_json_other_uses_original"
         >:: test_preference_to_json_other_uses_original;
         "test_parse_profile_and_scoped_mute_viewer"
         >:: test_parse_profile_and_scoped_mute_viewer;
         "test_parse_profile_links" >:: test_parse_profile_links;
         "test_bsky_app_state_hide_post_view_counts"
         >:: test_bsky_app_state_hide_post_view_counts;
         "test_get_preferences_auth_skipped"
         >:: test_get_preferences_auth_skipped;
       ]

let () = run_test_tt_main suite
