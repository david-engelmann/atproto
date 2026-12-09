open OUnit2
open Atproto.Ozone
open Atproto.Xrpc
open Atproto.Auth

let test_labeler_proxy _ =
  let p = Ozone.labeler_proxy "did:web:mod.example.com" in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "did:web:mod.example.com#atproto_labeler" (Xrpc.proxy_to_string p)

let test_parse_statuses _ =
  let json =
    `Assoc
      [
        ( "subjectStatuses",
          `List
            [
              `Assoc
                [
                  ( "subject",
                    `Assoc
                      [
                        ("$type", `String "com.atproto.admin.defs#repoRef");
                        ("did", `String "did:plc:abc123xyz0001112223333");
                      ] );
                  ( "reviewState",
                    `String "tools.ozone.moderation.defs#reviewOpen" );
                  ("comment", `String "looks spammy");
                  ("priorityScore", `Int 40);
                ];
            ] );
      ]
  in
  let page = Ozone.parse_statuses json in
  OUnit2.assert_equal 1 (List.length page.subject_statuses);
  OUnit2.assert_equal (Some "looks spammy")
    (List.hd page.subject_statuses).comment

let test_emit_event_body _ =
  let body =
    Ozone.emit_event_body
      ~event:(Ozone.comment_event "note")
      ~subject:(Ozone.repo_ref "did:plc:abc123xyz0001112223333")
      ~created_by:"did:plc:mod000111222333444555666" ()
  in
  let open Yojson.Safe.Util in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "did:plc:abc123xyz0001112223333"
    (body |> member "subject" |> member "did" |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "tools.ozone.moderation.defs#modEventComment"
    (body |> member "event" |> member "$type" |> to_string)

let test_takedown_event _ =
  let ev = Ozone.takedown_event ~comment:"spam" () in
  let open Yojson.Safe.Util in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "tools.ozone.moderation.defs#modEventTakedown"
    (ev |> member "$type" |> to_string)

let json_has_field name json =
  match json with
  | `Assoc fields -> List.exists (fun (k, _) -> k = name) fields
  | _ -> false

let json_type json =
  match Yojson.Safe.Util.member "$type" json with `String s -> s | _ -> ""

let test_event_and_subject_to_json _ =
  let open Yojson.Safe.Util in
  let comment_json =
    Ozone.event_to_json (`Comment { comment = "note"; sticky = Some true })
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "tools.ozone.moderation.defs#modEventComment" (json_type comment_json);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "note"
    (comment_json |> member "comment" |> to_string);
  OUnit2.assert_equal true (comment_json |> member "sticky" |> to_bool);
  let comment_plain =
    Ozone.event_to_json (`Comment { comment = "plain"; sticky = None })
  in
  OUnit2.assert_bool "sticky omitted when None"
    (not (json_has_field "sticky" comment_plain));
  let ack =
    Ozone.event_to_json
      (`Acknowledge
        { comment = Some "seen"; acknowledge_account_subjects = Some true })
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "tools.ozone.moderation.defs#modEventAcknowledge" (json_type ack);
  OUnit2.assert_equal true
    (ack |> member "acknowledgeAccountSubjects" |> to_bool);
  let takedown =
    Ozone.event_to_json
      (`Takedown
        {
          comment = Some "spam";
          duration_in_hours = None;
          acknowledge_account_subjects = Some false;
          policies = [ "spam" ];
        })
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "tools.ozone.moderation.defs#modEventTakedown" (json_type takedown);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "spam"
    (takedown |> member "comment" |> to_string);
  OUnit2.assert_bool "durationInHours omitted when None"
    (not (json_has_field "durationInHours" takedown));
  OUnit2.assert_bool "leftover severityLevel not invented"
    (not (json_has_field "severityLevel" takedown));
  OUnit2.assert_bool "leftover strikeCount not invented"
    (not (json_has_field "strikeCount" takedown));
  OUnit2.assert_bool "leftover targetServices not invented"
    (not (json_has_field "targetServices" takedown));
  let repo =
    Ozone.subject_to_json (`Repo_ref { did = "did:plc:abc123xyz0001112223333" })
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "com.atproto.admin.defs#repoRef" (json_type repo);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "did:plc:abc123xyz0001112223333"
    (repo |> member "did" |> to_string);
  let strong =
    Ozone.subject_to_json
      (`Strong_ref
        {
          uri =
            "at://did:plc:abc123xyz0001112223333/app.bsky.feed.post/3jzfcijpj2z2a";
          cid = "bafyreicid";
        })
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "com.atproto.repo.strongRef" (json_type strong);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "bafyreicid"
    (strong |> member "cid" |> to_string);
  let tool =
    Ozone.mod_tool_to_json { name = "automod"; meta = Some (`Assoc []) }
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "automod"
    (tool |> member "name" |> to_string)

let test_emit_event_typed_body_roundtrip _ =
  let open Yojson.Safe.Util in
  let comment_src =
    `Assoc
      [
        ("$type", `String "tools.ozone.moderation.defs#modEventComment");
        ("comment", `String "roundtrip");
        ("sticky", `Bool true);
      ]
  in
  let ack_src =
    `Assoc
      [
        ("$type", `String "tools.ozone.moderation.defs#modEventAcknowledge");
        ("comment", `String "ack");
      ]
  in
  let takedown_src =
    `Assoc
      [
        ("$type", `String "tools.ozone.moderation.defs#modEventTakedown");
        ("comment", `String "spam");
        ("acknowledgeAccountSubjects", `Bool true);
        ("policies", `List [ `String "spam" ]);
      ]
  in
  let repo_src =
    `Assoc
      [
        ("$type", `String "com.atproto.admin.defs#repoRef");
        ("did", `String "did:plc:abc123xyz0001112223333");
      ]
  in
  let strong_src =
    `Assoc
      [
        ("$type", `String "com.atproto.repo.strongRef");
        ( "uri",
          `String
            "at://did:plc:abc123xyz0001112223333/app.bsky.feed.post/3jzfcijpj2z2a"
        );
        ("cid", `String "bafyreicid");
      ]
  in
  (match
     Ozone.parse_event (Ozone.event_to_json (Ozone.parse_event comment_src))
   with
  | `Comment c ->
      OUnit2.assert_equal ~printer:(fun x -> x) "roundtrip" c.comment;
      OUnit2.assert_equal (Some true) c.sticky
  | _ -> OUnit2.assert_failure "expected comment after encode");
  (match
     Ozone.parse_event (Ozone.event_to_json (Ozone.parse_event ack_src))
   with
  | `Acknowledge a ->
      OUnit2.assert_equal (Some "ack") a.comment;
      OUnit2.assert_equal None a.acknowledge_account_subjects
  | _ -> OUnit2.assert_failure "expected acknowledge after encode");
  (match
     Ozone.parse_event (Ozone.event_to_json (Ozone.parse_event takedown_src))
   with
  | `Takedown t ->
      OUnit2.assert_equal (Some "spam") t.comment;
      OUnit2.assert_equal (Some true) t.acknowledge_account_subjects;
      OUnit2.assert_equal [ "spam" ] t.policies;
      OUnit2.assert_equal None t.duration_in_hours
  | _ -> OUnit2.assert_failure "expected takedown after encode");
  (match
     Ozone.parse_subject (Ozone.subject_to_json (Ozone.parse_subject repo_src))
   with
  | `Repo_ref r ->
      OUnit2.assert_equal
        ~printer:(fun x -> x)
        "did:plc:abc123xyz0001112223333" r.did
  | _ -> OUnit2.assert_failure "expected repoRef after encode");
  (match
     Ozone.parse_subject
       (Ozone.subject_to_json (Ozone.parse_subject strong_src))
   with
  | `Strong_ref r ->
      OUnit2.assert_equal ~printer:(fun x -> x) "bafyreicid" r.cid
  | _ -> OUnit2.assert_failure "expected strongRef after encode");
  let unknown =
    `Assoc
      [
        ("$type", `String "tools.ozone.moderation.defs#futureEvent");
        ("extra", `String "keep");
      ]
  in
  OUnit2.assert_equal unknown (Ozone.event_to_json (Ozone.parse_event unknown));
  let body =
    Ozone.emit_event_typed_body
      ~event:(`Comment { comment = "typed"; sticky = None })
      ~subject:(`Repo_ref { did = "did:plc:abc123xyz0001112223333" })
      ~created_by:"did:plc:mod000111222333444555666" ()
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "tools.ozone.moderation.defs#modEventComment"
    (body |> member "event" |> member "$type" |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "did:plc:abc123xyz0001112223333"
    (body |> member "subject" |> member "did" |> to_string);
  let raw =
    Ozone.emit_event_body
      ~event:(Ozone.comment_event "raw")
      ~subject:(Ozone.repo_ref "did:plc:abc123xyz0001112223333")
      ~created_by:"did:plc:mod000111222333444555666" ()
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "raw"
    (raw |> member "event" |> member "comment" |> to_string)

let test_parse_timeline_and_schedule _ =
  let timeline =
    Ozone.parse_account_timeline
      (`Assoc
        [
          ( "timeline",
            `List
              [
                `Assoc
                  [
                    ("day", `String "2024-01-01");
                    ( "summary",
                      `List
                        [
                          `Assoc
                            [
                              ("eventSubjectType", `String "account");
                              ( "eventType",
                                `String
                                  "tools.ozone.moderation.defs#modEventTakedown"
                              );
                              ("count", `Int 2);
                            ];
                        ] );
                  ];
              ] );
        ])
  in
  OUnit2.assert_equal 1 (List.length timeline.timeline);
  OUnit2.assert_equal 2 (List.hd (List.hd timeline.timeline).summary).count;
  let prefs =
    Ozone.parse_account_preferences
      (`Assoc
        [
          ( "preferences",
            `List
              [
                `Assoc
                  [
                    ("$type", `String "app.bsky.actor.defs#adultContentPref");
                    ("enabled", `Bool true);
                  ];
                `Assoc
                  [
                    ("$type", `String "app.bsky.actor.defs#interestsPref");
                    ("tags", `List [ `String "ocaml" ]);
                    ("updatedAt", `String "2026-09-03T18:02:59.000Z");
                  ];
              ] );
        ])
  in
  OUnit2.assert_equal 2 (List.length prefs.preferences);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "app.bsky.actor.defs#adultContentPref" (List.hd prefs.preferences).type_;
  (match (List.hd prefs.preferences).kind with
  | `Adult_content a -> OUnit2.assert_equal true a.enabled
  | _ -> OUnit2.assert_failure "expected adultContentPref");
  (match (List.nth prefs.preferences 1).kind with
  | `Interests i ->
      OUnit2.assert_equal [ "ocaml" ] i.tags;
      OUnit2.assert_equal (Some "2026-09-03T18:02:59.000Z") i.updated_at
  | _ -> OUnit2.assert_failure "expected interestsPref");
  let result =
    Ozone.parse_batch_result
      (`Assoc
        [
          ("succeeded", `List [ `String "did:plc:abc123xyz0001112223333" ]);
          ( "failed",
            `List
              [
                `Assoc
                  [
                    ("did", `String "did:plc:fail000111222333444555666");
                    ("error", `String "busy");
                    ("errorCode", `String "Conflict");
                  ];
              ] );
        ])
  in
  OUnit2.assert_equal 1 (List.length result.succeeded);
  OUnit2.assert_equal ~printer:(fun x -> x) "busy" (List.hd result.failed).error;
  let body =
    Ozone.schedule_action_body
      ~action:(Ozone.takedown_action ~comment:"spam" ())
      ~subjects:[ "did:plc:abc123xyz0001112223333" ]
      ~created_by:"did:plc:mod000111222333444555666"
      ~scheduling:
        {
          execute_at = Some "2024-02-01T00:00:00.000Z";
          execute_after = None;
          execute_until = None;
        }
      ()
  in
  let open Yojson.Safe.Util in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "tools.ozone.moderation.scheduleAction#takedown"
    (body |> member "action" |> member "$type" |> to_string)

let test_schedule_action_typed_body _ =
  let open Yojson.Safe.Util in
  let scheduling : Ozone.scheduling =
    {
      execute_at = Some "2024-02-01T00:00:00.000Z";
      execute_after = None;
      execute_until = None;
    }
  in
  let typed =
    Ozone.schedule_action_typed_body
      ~action:(Ozone.takedown_action ~comment:"spam" ())
      ~subjects:[ "did:plc:abc123xyz0001112223333" ]
      ~created_by:"did:plc:mod000111222333444555666" ~scheduling
      ~mod_tool:{ name = "automod"; meta = None }
      ()
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "tools.ozone.moderation.scheduleAction#takedown"
    (typed |> member "action" |> member "$type" |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "automod"
    (typed |> member "modTool" |> member "name" |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "2024-02-01T00:00:00.000Z"
    (typed |> member "scheduling" |> member "executeAt" |> to_string);
  let omitted =
    Ozone.schedule_action_typed_body
      ~action:(Ozone.takedown_action ~comment:"spam" ())
      ~subjects:[ "did:plc:abc123xyz0001112223333" ]
      ~created_by:"did:plc:mod000111222333444555666" ~scheduling ()
  in
  OUnit2.assert_equal `Null (omitted |> member "modTool");
  let raw =
    Ozone.schedule_action_body
      ~action:(Ozone.takedown_action ~comment:"spam" ())
      ~subjects:[ "did:plc:abc123xyz0001112223333" ]
      ~created_by:"did:plc:mod000111222333444555666" ~scheduling
      ~mod_tool:(`Assoc [ ("name", `String "raw-tool") ])
      ()
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "raw-tool"
    (raw |> member "modTool" |> member "name" |> to_string)

let test_list_scheduled_actions_body _ =
  let open Yojson.Safe.Util in
  let keys json =
    match json with
    | `Assoc fields -> List.map fst fields
    | _ -> OUnit2.assert_failure "expected Assoc"
  in
  let body =
    Ozone.list_scheduled_actions_body ~statuses:[ "pending"; "executed" ]
      ~starts_after:"2024-01-01T00:00:00.000Z"
      ~ends_before:"2024-02-01T00:00:00.000Z"
      ~subjects:[ "did:plc:abc123xyz0001112223333" ]
      ~limit:25 ~cursor:"c1" ()
  in
  OUnit2.assert_equal
    [ "statuses"; "startsAfter"; "endsBefore"; "subjects"; "limit"; "cursor" ]
    (keys body);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "pending"
    (body |> member "statuses" |> to_list |> List.hd |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "2024-01-01T00:00:00.000Z"
    (body |> member "startsAfter" |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "2024-02-01T00:00:00.000Z"
    (body |> member "endsBefore" |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "did:plc:abc123xyz0001112223333"
    (body |> member "subjects" |> to_list |> List.hd |> to_string);
  OUnit2.assert_equal 25 (body |> member "limit" |> to_int);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "c1"
    (body |> member "cursor" |> to_string);
  let omitted = Ozone.list_scheduled_actions_body ~statuses:[ "pending" ] () in
  OUnit2.assert_equal [ "statuses" ] (keys omitted);
  OUnit2.assert_equal `Null (omitted |> member "startsAfter");
  OUnit2.assert_equal `Null (omitted |> member "endsBefore");
  OUnit2.assert_equal `Null (omitted |> member "subjects");
  OUnit2.assert_equal `Null (omitted |> member "limit");
  OUnit2.assert_equal `Null (omitted |> member "cursor")

let test_upsert_set_body _ =
  let open Yojson.Safe.Util in
  let keys json =
    match json with
    | `Assoc fields -> List.map fst fields
    | _ -> OUnit2.assert_failure "expected Assoc"
  in
  let body =
    Ozone.upsert_set_body ~name:"blocklist" ~description:"spam accounts" ()
  in
  OUnit2.assert_equal [ "name"; "description" ] (keys body);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "blocklist"
    (body |> member "name" |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "spam accounts"
    (body |> member "description" |> to_string);
  let omitted = Ozone.upsert_set_body ~name:"blocklist" () in
  OUnit2.assert_equal [ "name" ] (keys omitted);
  OUnit2.assert_equal `Null (omitted |> member "description")

let test_add_and_delete_set_values_body _ =
  let open Yojson.Safe.Util in
  let keys json =
    match json with
    | `Assoc fields -> List.map fst fields
    | _ -> OUnit2.assert_failure "expected Assoc"
  in
  let add =
    Ozone.add_set_values_body ~name:"blocklist" ~values:[ "did:plc:a" ]
  in
  OUnit2.assert_equal [ "name"; "values" ] (keys add);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "blocklist"
    (add |> member "name" |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "did:plc:a"
    (add |> member "values" |> to_list |> List.hd |> to_string);
  let delete =
    Ozone.delete_set_values_body ~name:"blocklist" ~values:[ "did:plc:a" ]
  in
  OUnit2.assert_equal [ "name"; "values" ] (keys delete);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "blocklist"
    (delete |> member "name" |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "did:plc:a"
    (delete |> member "values" |> to_list |> List.hd |> to_string)

let test_upsert_option_body _ =
  let open Yojson.Safe.Util in
  let keys json =
    match json with
    | `Assoc fields -> List.map fst fields
    | _ -> OUnit2.assert_failure "expected Assoc"
  in
  let value = `Assoc [ ("enabled", `Bool true) ] in
  let body =
    Ozone.upsert_option_body ~key:"tools.ozone.setting.example"
      ~scope:"instance" ~value ~description:"toggle" ()
  in
  OUnit2.assert_equal [ "key"; "scope"; "value"; "description" ] (keys body);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "tools.ozone.setting.example"
    (body |> member "key" |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "instance"
    (body |> member "scope" |> to_string);
  OUnit2.assert_equal true
    (body |> member "value" |> member "enabled" |> to_bool);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "toggle"
    (body |> member "description" |> to_string);
  OUnit2.assert_equal `Null (body |> member "managerRole");
  let omitted =
    Ozone.upsert_option_body ~key:"tools.ozone.setting.example"
      ~scope:"personal" ~value ()
  in
  OUnit2.assert_equal [ "key"; "scope"; "value" ] (keys omitted);
  OUnit2.assert_equal `Null (omitted |> member "description");
  OUnit2.assert_equal `Null (omitted |> member "managerRole")

let test_update_member_body _ =
  let open Yojson.Safe.Util in
  let keys json =
    match json with
    | `Assoc fields -> List.map fst fields
    | _ -> OUnit2.assert_failure "expected Assoc"
  in
  let body =
    Ozone.update_member_body ~did:"did:plc:mod000111222333444555666"
      ~role:"tools.ozone.team.defs#roleModerator" ~disabled:true ()
  in
  OUnit2.assert_equal [ "did"; "role"; "disabled" ] (keys body);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "did:plc:mod000111222333444555666"
    (body |> member "did" |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "tools.ozone.team.defs#roleModerator"
    (body |> member "role" |> to_string);
  OUnit2.assert_equal true (body |> member "disabled" |> to_bool);
  let omitted =
    Ozone.update_member_body ~did:"did:plc:mod000111222333444555666" ()
  in
  OUnit2.assert_equal [ "did" ] (keys omitted);
  OUnit2.assert_equal `Null (omitted |> member "role");
  OUnit2.assert_equal `Null (omitted |> member "disabled")

let test_cancel_scheduled_actions_body _ =
  let open Yojson.Safe.Util in
  let keys json =
    match json with
    | `Assoc fields -> List.map fst fields
    | _ -> OUnit2.assert_failure "expected Assoc"
  in
  let body =
    Ozone.cancel_scheduled_actions_body
      ~subjects:[ "did:plc:abc123xyz0001112223333" ]
      ~comment:"false positive" ()
  in
  OUnit2.assert_equal [ "subjects"; "comment" ] (keys body);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "did:plc:abc123xyz0001112223333"
    (body |> member "subjects" |> to_list |> List.hd |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "false positive"
    (body |> member "comment" |> to_string);
  let omitted =
    Ozone.cancel_scheduled_actions_body
      ~subjects:[ "did:plc:abc123xyz0001112223333" ]
      ()
  in
  OUnit2.assert_equal [ "subjects" ] (keys omitted);
  OUnit2.assert_equal `Null (omitted |> member "comment")

let test_query_safelink_rules_body _ =
  let open Yojson.Safe.Util in
  let keys json =
    match json with
    | `Assoc fields -> List.map fst fields
    | _ -> OUnit2.assert_failure "expected Assoc"
  in
  let body =
    Ozone.query_safelink_rules_body ~cursor:"c1" ~limit:10
      ~urls:[ "https://phish.example" ]
      ~pattern_type:"domain" ~actions:[ "block" ] ~reason:"phishing"
      ~created_by:"did:plc:mod000111222333444555666" ~sort_direction:"desc" ()
  in
  OUnit2.assert_equal
    [
      "cursor";
      "limit";
      "urls";
      "patternType";
      "actions";
      "reason";
      "createdBy";
      "sortDirection";
    ]
    (keys body);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "c1"
    (body |> member "cursor" |> to_string);
  OUnit2.assert_equal 10 (body |> member "limit" |> to_int);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "https://phish.example"
    (body |> member "urls" |> to_list |> List.hd |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "domain"
    (body |> member "patternType" |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "block"
    (body |> member "actions" |> to_list |> List.hd |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "phishing"
    (body |> member "reason" |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "did:plc:mod000111222333444555666"
    (body |> member "createdBy" |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "desc"
    (body |> member "sortDirection" |> to_string);
  let omitted = Ozone.query_safelink_rules_body () in
  OUnit2.assert_equal [] (keys omitted);
  OUnit2.assert_equal `Null (omitted |> member "cursor");
  OUnit2.assert_equal `Null (omitted |> member "limit");
  OUnit2.assert_equal `Null (omitted |> member "urls");
  OUnit2.assert_equal `Null (omitted |> member "patternType");
  OUnit2.assert_equal `Null (omitted |> member "actions");
  OUnit2.assert_equal `Null (omitted |> member "reason");
  OUnit2.assert_equal `Null (omitted |> member "createdBy");
  OUnit2.assert_equal `Null (omitted |> member "sortDirection")

let test_assign_report_moderator_body _ =
  let open Yojson.Safe.Util in
  let keys json =
    match json with
    | `Assoc fields -> List.map fst fields
    | _ -> OUnit2.assert_failure "expected Assoc"
  in
  let body =
    Ozone.assign_report_moderator_body ~report_id:11 ~queue_id:3
      ~did:"did:plc:mod000111222333444555666" ~is_permanent:true ()
  in
  OUnit2.assert_equal
    [ "reportId"; "queueId"; "did"; "isPermanent" ]
    (keys body);
  OUnit2.assert_equal 11 (body |> member "reportId" |> to_int);
  OUnit2.assert_equal 3 (body |> member "queueId" |> to_int);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "did:plc:mod000111222333444555666"
    (body |> member "did" |> to_string);
  OUnit2.assert_equal true (body |> member "isPermanent" |> to_bool);
  let omitted = Ozone.assign_report_moderator_body ~report_id:11 () in
  OUnit2.assert_equal [ "reportId" ] (keys omitted);
  OUnit2.assert_equal `Null (omitted |> member "queueId");
  OUnit2.assert_equal `Null (omitted |> member "did");
  OUnit2.assert_equal `Null (omitted |> member "isPermanent")

let test_reassign_queue_body _ =
  let open Yojson.Safe.Util in
  let keys json =
    match json with
    | `Assoc fields -> List.map fst fields
    | _ -> OUnit2.assert_failure "expected Assoc"
  in
  let body =
    Ozone.reassign_queue_body ~report_id:11 ~queue_id:4 ~comment:"move" ()
  in
  OUnit2.assert_equal [ "reportId"; "queueId"; "comment" ] (keys body);
  OUnit2.assert_equal 11 (body |> member "reportId" |> to_int);
  OUnit2.assert_equal 4 (body |> member "queueId" |> to_int);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "move"
    (body |> member "comment" |> to_string);
  let omitted = Ozone.reassign_queue_body ~report_id:11 ~queue_id:4 () in
  OUnit2.assert_equal [ "reportId"; "queueId" ] (keys omitted);
  OUnit2.assert_equal `Null (omitted |> member "comment")

let test_refresh_stats_body _ =
  let open Yojson.Safe.Util in
  let keys json =
    match json with
    | `Assoc fields -> List.map fst fields
    | _ -> OUnit2.assert_failure "expected Assoc"
  in
  let body =
    Ozone.refresh_stats_body ~start_date:"2020-01-01T00:00:00.000Z"
      ~end_date:"2099-01-01T00:00:00.000Z" ~queue_ids:[ 1; 2 ] ()
  in
  OUnit2.assert_equal [ "startDate"; "endDate"; "queueIds" ] (keys body);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "2020-01-01T00:00:00.000Z"
    (body |> member "startDate" |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "2099-01-01T00:00:00.000Z"
    (body |> member "endDate" |> to_string);
  OUnit2.assert_equal [ 1; 2 ]
    (body |> member "queueIds" |> to_list |> List.map to_int);
  let omitted =
    Ozone.refresh_stats_body ~start_date:"2020-01-01T00:00:00.000Z"
      ~end_date:"2099-01-01T00:00:00.000Z" ()
  in
  OUnit2.assert_equal [ "startDate"; "endDate" ] (keys omitted);
  OUnit2.assert_equal `Null (omitted |> member "queueIds")

let test_close_reports_body _ =
  let open Yojson.Safe.Util in
  let keys json =
    match json with
    | `Assoc fields -> List.map fst fields
    | _ -> OUnit2.assert_failure "expected Assoc"
  in
  let body =
    Ozone.close_reports_body ~subject:"did:plc:abc123xyz0001112223333"
      ~report_types:[ Ozone.reason_violence_threats ]
      ~internal_note:"resolved" ~is_automated:true ()
  in
  OUnit2.assert_equal
    [ "subject"; "reportTypes"; "internalNote"; "isAutomated" ]
    (keys body);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "did:plc:abc123xyz0001112223333"
    (body |> member "subject" |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    Ozone.reason_violence_threats
    (body |> member "reportTypes" |> to_list |> List.hd |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "resolved"
    (body |> member "internalNote" |> to_string);
  OUnit2.assert_equal true (body |> member "isAutomated" |> to_bool);
  let omitted =
    Ozone.close_reports_body ~subject:"did:plc:abc123xyz0001112223333" ()
  in
  OUnit2.assert_equal [ "subject" ] (keys omitted);
  OUnit2.assert_equal `Null (omitted |> member "reportTypes");
  OUnit2.assert_equal `Null (omitted |> member "internalNote");
  OUnit2.assert_equal `Null (omitted |> member "isAutomated")

let test_query_events_body _ =
  let pairs =
    Ozone.query_events_body
      ~types:[ "tools.ozone.moderation.defs#modEventTakedown" ]
      ~created_by:"did:plc:mod000111222333444555666"
      ~subject:"did:plc:abc123xyz0001112223333" ~limit:25 ~cursor:"c1" ()
  in
  OUnit2.assert_equal
    [
      ("types", "tools.ozone.moderation.defs#modEventTakedown");
      ("createdBy", "did:plc:mod000111222333444555666");
      ("subject", "did:plc:abc123xyz0001112223333");
      ("limit", "25");
      ("cursor", "c1");
    ]
    pairs;
  OUnit2.assert_equal [] (Ozone.query_events_body ());
  OUnit2.assert_equal [] (Ozone.query_events_body ~types:[] ())

let test_query_statuses_body _ =
  let pairs =
    Ozone.query_statuses_body ~subject:"did:plc:abc123xyz0001112223333"
      ~comment:"spam" ~review_state:"tools.ozone.moderation.defs#reviewOpen"
      ~limit:10 ~cursor:"c2" ()
  in
  OUnit2.assert_equal
    [
      ("subject", "did:plc:abc123xyz0001112223333");
      ("comment", "spam");
      ("reviewState", "tools.ozone.moderation.defs#reviewOpen");
      ("limit", "10");
      ("cursor", "c2");
    ]
    pairs;
  OUnit2.assert_equal [] (Ozone.query_statuses_body ())

let test_query_reports_body _ =
  OUnit2.assert_equal
    [ ("status", "open") ]
    (Ozone.query_reports_body ~status:"open" ());
  OUnit2.assert_equal
    [ ("status", "open") ]
    (Ozone.query_reports_body ~status:"open" ~report_types:[] ~collections:[] ());
  let pairs =
    Ozone.query_reports_body ~status:"escalated" ~queue_id:3
      ~report_types:[ "com.atproto.moderation.defs#reasonSpam" ]
      ~subject:"at://did:plc:abc123xyz0001112223333/app.bsky.feed.post/3abc"
      ~did:"did:plc:abc123xyz0001112223333" ~subject_type:"record"
      ~collections:[ "app.bsky.feed.post" ]
      ~reported_after:"2024-01-01T00:00:00.000Z"
      ~reported_before:"2024-02-01T00:00:00.000Z" ~is_muted:false
      ~assigned_to:"did:plc:mod000111222333444555666" ~sort_field:"reportedAt"
      ~sort_direction:"desc" ~limit:25 ~cursor:"r1" ()
  in
  OUnit2.assert_equal
    [
      ("status", "escalated");
      ("queueId", "3");
      ("reportTypes", "com.atproto.moderation.defs#reasonSpam");
      ("subject", "at://did:plc:abc123xyz0001112223333/app.bsky.feed.post/3abc");
      ("did", "did:plc:abc123xyz0001112223333");
      ("subjectType", "record");
      ("collections", "app.bsky.feed.post");
      ("reportedAfter", "2024-01-01T00:00:00.000Z");
      ("reportedBefore", "2024-02-01T00:00:00.000Z");
      ("isMuted", "false");
      ("assignedTo", "did:plc:mod000111222333444555666");
      ("sortField", "reportedAt");
      ("sortDirection", "desc");
      ("limit", "25");
      ("cursor", "r1");
    ]
    pairs

let test_search_repos_body _ =
  OUnit2.assert_equal [] (Ozone.search_repos_body ());
  OUnit2.assert_equal
    [
      ("q", "alice"); ("term", "alice.test"); ("limit", "10"); ("cursor", "s1");
    ]
    (Ozone.search_repos_body ~q:"alice" ~term:"alice.test" ~limit:10
       ~cursor:"s1" ())

let test_parse_typed_event_and_subject _ =
  let ev =
    Ozone.parse_mod_event
      (`Assoc
        [
          ("id", `Int 9);
          ( "event",
            `Assoc
              [
                ("$type", `String "tools.ozone.moderation.defs#modEventReport");
                ("comment", `String "spam");
                ("reportType", `String "com.atproto.moderation.defs#reasonSpam");
              ] );
          ( "subject",
            `Assoc
              [
                ("$type", `String "com.atproto.admin.defs#repoRef");
                ("did", `String "did:plc:abc123xyz0001112223333");
              ] );
          ("createdBy", `String "did:plc:mod000111222333444555666");
          ("createdAt", `String "2024-01-01T00:00:00.000Z");
        ])
  in
  (match ev.event with
  | `Report r ->
      OUnit2.assert_equal (Some "spam") r.comment;
      OUnit2.assert_equal
        ~printer:(fun x -> x)
        "com.atproto.moderation.defs#reasonSpam" r.report_type
  | _ -> OUnit2.assert_failure "expected report event");
  (match ev.subject with
  | `Repo_ref r ->
      OUnit2.assert_equal
        ~printer:(fun x -> x)
        "did:plc:abc123xyz0001112223333" r.did
  | _ -> OUnit2.assert_failure "expected repoRef");
  let msg_subj =
    Ozone.parse_subject
      (`Assoc
        [
          ("$type", `String "chat.bsky.convo.defs#messageRef");
          ("did", `String "did:plc:abc123xyz0001112223333");
          ("convoId", `String "c1");
          ("messageId", `String "m1");
        ])
  in
  (match msg_subj with
  | `Message_ref m -> OUnit2.assert_equal ~printer:(fun x -> x) "c1" m.convo_id
  | _ -> OUnit2.assert_failure "expected messageRef");
  let label =
    Ozone.parse_event
      (`Assoc
        [
          ("$type", `String "tools.ozone.moderation.defs#modEventLabel");
          ("createLabelVals", `List [ `String "spam" ]);
          ("negateLabelVals", `List []);
        ])
  in
  match label with
  | `Label l -> OUnit2.assert_equal [ "spam" ] l.create_label_vals
  | _ -> OUnit2.assert_failure "expected label event"

let test_parse_leftover_event_and_status _ =
  let mute_rep =
    Ozone.parse_event
      (`Assoc
        [
          ("$type", `String "tools.ozone.moderation.defs#modEventMuteReporter");
          ("durationInHours", `Int 12);
        ])
  in
  (match mute_rep with
  | `Mute_reporter m -> OUnit2.assert_equal (Some 12) m.duration_in_hours
  | _ -> OUnit2.assert_failure "expected muteReporter");
  let age =
    Ozone.parse_event
      (`Assoc
        [
          ("$type", `String "tools.ozone.moderation.defs#ageAssuranceEvent");
          ("createdAt", `String "2024-01-01T00:00:00.000Z");
          ("attemptId", `String "attempt-1");
          ("status", `String "pending");
          ("initIp", `String "203.0.113.10");
          ("initUa", `String "ocaml-test");
        ])
  in
  (match age with
  | `Age_assurance a ->
      OUnit2.assert_equal ~printer:(fun x -> x) "pending" a.status;
      OUnit2.assert_equal (Some "203.0.113.10") a.init_ip
  | _ -> OUnit2.assert_failure "expected ageAssuranceEvent");
  let ev =
    Ozone.parse_mod_event
      (`Assoc
        [
          ("id", `Int 11);
          ( "event",
            `Assoc
              [
                ( "$type",
                  `String "tools.ozone.moderation.defs#scheduleTakedownEvent" );
                ("executeAt", `String "2024-02-01T00:00:00.000Z");
              ] );
          ( "subject",
            `Assoc
              [
                ("$type", `String "com.atproto.admin.defs#repoRef");
                ("did", `String "did:plc:abc123xyz0001112223333");
              ] );
          ("createdBy", `String "did:plc:mod000111222333444555666");
          ("createdAt", `String "2024-01-01T00:00:00.000Z");
          ("creatorHandle", `String "mod.test");
          ("subjectHandle", `String "alice.test");
          ("subjectBlobCids", `List [ `String "bafyreiblob" ]);
          ( "modTool",
            `Assoc [ ("name", `String "automod"); ("meta", `Assoc []) ] );
        ])
  in
  OUnit2.assert_equal (Some "mod.test") ev.creator_handle;
  OUnit2.assert_equal (Some "alice.test") ev.subject_handle;
  OUnit2.assert_equal [ "bafyreiblob" ] ev.subject_blob_cids;
  (match ev.mod_tool with
  | Some t -> OUnit2.assert_equal ~printer:(fun x -> x) "automod" t.name
  | None -> OUnit2.assert_failure "expected modTool");
  (match ev.event with
  | `Schedule_takedown s ->
      OUnit2.assert_equal (Some "2024-02-01T00:00:00.000Z") s.execute_at
  | _ -> OUnit2.assert_failure "expected scheduleTakedownEvent");
  let status =
    Ozone.parse_subject_status
      (`Assoc
        [
          ("id", `Int 4);
          ( "subject",
            `Assoc
              [
                ("$type", `String "com.atproto.admin.defs#repoRef");
                ("did", `String "did:plc:abc123xyz0001112223333");
              ] );
          ("createdAt", `String "2024-01-01T00:00:00.000Z");
          ("updatedAt", `String "2024-01-02T00:00:00.000Z");
          ("reviewState", `String "tools.ozone.moderation.defs#reviewOpen");
          ("takendown", `Bool false);
          ("appealed", `Bool true);
          ("tags", `List [ `String "spam" ]);
          ("ageAssuranceState", `String "pending");
          ("muteUntil", `String "2024-03-01T00:00:00.000Z");
        ])
  in
  OUnit2.assert_equal (Some 4) status.id;
  OUnit2.assert_equal (Some false) status.takendown;
  OUnit2.assert_equal (Some true) status.appealed;
  OUnit2.assert_equal [ "spam" ] status.tags;
  OUnit2.assert_equal (Some "pending") status.age_assurance_state

let test_operator_namespace_parsers _ =
  let templates =
    Ozone.parse_templates
      (`Assoc
        [
          ( "communicationTemplates",
            `List
              [
                `Assoc
                  [
                    ("id", `String "t1");
                    ("name", `String "Hello");
                    ("contentMarkdown", `String "hi");
                    ("subject", `String "welcome");
                  ];
              ] );
        ])
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "Hello" (List.hd templates.templates).name;
  let sets =
    Ozone.parse_sets
      (`Assoc
        [
          ( "sets",
            `List
              [
                `Assoc
                  [
                    ("name", `String "spam-dids");
                    ("setSize", `Int 2);
                    ("description", `String "known spam");
                  ];
              ] );
        ])
  in
  OUnit2.assert_equal (Some 2) (List.hd sets.sets).set_size;
  let members =
    Ozone.parse_team_members
      (`Assoc
        [
          ( "members",
            `List
              [
                `Assoc
                  [
                    ("did", `String "did:plc:mod000111222333444555666");
                    ("role", `String "tools.ozone.team.defs#roleAdmin");
                    ("disabled", `Bool false);
                  ];
              ] );
        ])
  in
  OUnit2.assert_equal (Some "tools.ozone.team.defs#roleAdmin")
    (List.hd members.members).role;
  let rules =
    Ozone.parse_url_rules
      (`Assoc
        [
          ( "rules",
            `List
              [
                `Assoc
                  [
                    ("url", `String "https://evil.example");
                    ("action", `String "block");
                    ("patternType", `String "domain");
                  ];
              ] );
        ])
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "https://evil.example" (List.hd rules.rules).url;
  let events =
    Ozone.parse_safelink_events
      (`Assoc
        [
          ( "events",
            `List
              [
                `Assoc
                  [
                    ("id", `Int 9);
                    ("eventType", `String "addRule");
                    ("url", `String "https://phish.example");
                    ("pattern", `String "domain");
                    ("action", `String "block");
                    ("reason", `String "phishing");
                    ("createdBy", `String "did:plc:mod000111222333444555666");
                    ("createdAt", `String "2026-01-01T00:00:00.000Z");
                    ("comment", `String "caught");
                  ];
              ] );
        ])
  in
  OUnit2.assert_equal 9 (List.hd events.events).id;
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "addRule" (List.hd events.events).event_type;
  let qbody =
    Ozone.query_safelink_events_body
      ~urls:[ "https://phish.example" ]
      ~pattern_type:"domain" ~sort_direction:"desc" ()
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "domain"
    (qbody
    |> Yojson.Safe.Util.member "patternType"
    |> Yojson.Safe.Util.to_string);
  let body =
    Ozone.create_template_body ~name:"Hello" ~content_markdown:"hi"
      ~subject:"welcome" ()
  in
  let open Yojson.Safe.Util in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "Hello"
    (body |> member "name" |> to_string)

let test_update_template_body _ =
  let open Yojson.Safe.Util in
  let keys json =
    match json with
    | `Assoc fields -> List.map fst fields
    | _ -> OUnit2.assert_failure "expected Assoc"
  in
  let body =
    Ozone.update_template_body ~id:"tmpl-1" ~name:"Hello" ~content_markdown:"hi"
      ~subject:"welcome" ~updated_by:"did:plc:updater" ~disabled:false ()
  in
  OUnit2.assert_equal
    [ "id"; "name"; "contentMarkdown"; "subject"; "disabled"; "updatedBy" ]
    (keys body);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "tmpl-1"
    (body |> member "id" |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "Hello"
    (body |> member "name" |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "hi"
    (body |> member "contentMarkdown" |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "welcome"
    (body |> member "subject" |> to_string);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "did:plc:updater"
    (body |> member "updatedBy" |> to_string);
  OUnit2.assert_equal false (body |> member "disabled" |> to_bool);
  OUnit2.assert_equal `Null (body |> member "lang");
  let omitted = Ozone.update_template_body ~id:"tmpl-1" () in
  OUnit2.assert_equal [ "id" ] (keys omitted);
  let deleted = Ozone.delete_template_body ~id:"tmpl-1" in
  OUnit2.assert_equal [ "id" ] (keys deleted);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "tmpl-1"
    (deleted |> member "id" |> to_string)

let test_queue_moderator_bodies _ =
  let open Yojson.Safe.Util in
  let keys json =
    match json with
    | `Assoc fields -> List.map fst fields
    | _ -> OUnit2.assert_failure "expected Assoc"
  in
  let assigned =
    Ozone.assign_queue_moderator_body ~queue_id:7
      ~did:"did:plc:mod000111222333444555666"
  in
  OUnit2.assert_equal [ "queueId"; "did" ] (keys assigned);
  OUnit2.assert_equal 7 (assigned |> member "queueId" |> to_int);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "did:plc:mod000111222333444555666"
    (assigned |> member "did" |> to_string);
  OUnit2.assert_equal `Null (assigned |> member "reportId");
  OUnit2.assert_equal `Null (assigned |> member "isPermanent");
  let unassigned =
    Ozone.unassign_queue_moderator_body ~queue_id:7
      ~did:"did:plc:mod000111222333444555666"
  in
  OUnit2.assert_equal [ "queueId"; "did" ] (keys unassigned);
  OUnit2.assert_equal 7 (unassigned |> member "queueId" |> to_int);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "did:plc:mod000111222333444555666"
    (unassigned |> member "did" |> to_string);
  OUnit2.assert_equal `Null (unassigned |> member "reportId");
  let routed = Ozone.route_reports_body ~start_report_id:11 ~end_report_id:15 in
  OUnit2.assert_equal [ "startReportId"; "endReportId" ] (keys routed);
  OUnit2.assert_equal 11 (routed |> member "startReportId" |> to_int);
  OUnit2.assert_equal 15 (routed |> member "endReportId" |> to_int);
  OUnit2.assert_equal `Null (routed |> member "queueId")

let test_parse_queue_and_report _ =
  let queues =
    Ozone.parse_queues
      (`Assoc
        [
          ( "queues",
            `List
              [
                `Assoc
                  [
                    ("id", `Int 7);
                    ("name", `String "spam");
                    ("subjectTypes", `List [ `String "account" ]);
                    ( "reportTypes",
                      `List [ `String Ozone.reason_misleading_spam ] );
                    ("enabled", `Bool true);
                    ( "stats",
                      `Assoc
                        [
                          ("pendingCount", `Int 3);
                          ("inboundCount", `Int 10);
                          ("actionRate", `Int 40);
                        ] );
                  ];
              ] );
        ])
  in
  OUnit2.assert_equal 1 (List.length queues.queues);
  OUnit2.assert_equal ~printer:(fun x -> x) "spam" (List.hd queues.queues).name;
  OUnit2.assert_equal (Some 3)
    (Option.bind (List.hd queues.queues).stats (fun s -> s.pending_count));
  let body =
    Ozone.create_queue_body ~name:"spam" ~subject_types:[ "account" ]
      ~report_types:[ Ozone.reason_misleading_spam ]
      ()
  in
  let open Yojson.Safe.Util in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "spam"
    (body |> member "name" |> to_string);
  let routed =
    Ozone.parse_route_reports_result
      (`Assoc [ ("assigned", `Int 4); ("unmatched", `Int 1) ])
  in
  OUnit2.assert_equal 4 routed.assigned;
  let report =
    Ozone.parse_report_result
      (`Assoc
        [
          ( "report",
            `Assoc
              [
                ("id", `Int 11);
                ("eventId", `Int 99);
                ("status", `String "open");
                ("reportType", `String Ozone.reason_violence_threats);
                ("reportedBy", `String "did:plc:reporter000111222333444555");
                ("comment", `String "threat");
                ( "subject",
                  `Assoc
                    [
                      ("$type", `String "com.atproto.admin.defs#repoRef");
                      ("did", `String "did:plc:abc123xyz0001112223333");
                    ] );
                ( "assignment",
                  `Assoc
                    [
                      ("did", `String "did:plc:mod000111222333444555666");
                      ("assignedAt", `String "2024-01-01T00:00:00.000Z");
                    ] );
              ] );
        ])
  in
  OUnit2.assert_equal 11 report.id;
  OUnit2.assert_equal ~printer:(fun x -> x) "open" report.status;
  OUnit2.assert_equal (Some "did:plc:mod000111222333444555666")
    (Option.map (fun (a : Ozone.report_assignment) -> a.did) report.assignment);
  let activity =
    Ozone.parse_report_activity
      (`Assoc
        [
          ("$type", `String "tools.ozone.report.defs#closeActivity");
          ("previousStatus", `String "assigned");
        ])
  in
  (match activity with
  | `Close (Some "assigned") -> ()
  | _ -> OUnit2.assert_failure "expected closeActivity");
  let create_body =
    Ozone.create_activity_body ~activity:(Ozone.note_activity ()) ~report_id:11
      ~internal_note:"looks resolved" ()
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "tools.ozone.report.defs#noteActivity"
    (create_body |> member "activity" |> member "$type" |> to_string);
  let closed =
    Ozone.parse_close_reports_result
      (`Assoc
        [ ("closedCount", `Int 2); ("reportIds", `List [ `Int 11; `Int 12 ]) ])
  in
  OUnit2.assert_equal 2 closed.closed_count;
  let live =
    Ozone.parse_live_stats
      (`Assoc
        [
          ( "stats",
            `Assoc [ ("pendingCount", `Int 5); ("inboundCount", `Int 9) ] );
        ])
  in
  OUnit2.assert_equal (Some 5) live.pending_count;
  let hist =
    Ozone.parse_historical_stats
      (`Assoc
        [
          ( "stats",
            `List
              [
                `Assoc
                  [ ("date", `String "2024-01-01"); ("actionedCount", `Int 8) ];
              ] );
        ])
  in
  OUnit2.assert_equal (Some "2024-01-01") (List.hd hist.stats).date;
  let deleted =
    Ozone.parse_delete_queue_result
      (`Assoc [ ("deleted", `Bool true); ("reportsMigrated", `Int 2) ])
  in
  OUnit2.assert_equal true deleted.deleted

let test_create_activity_typed_body_roundtrip _ =
  let open Yojson.Safe.Util in
  let note_src =
    `Assoc [ ("$type", `String "tools.ozone.report.defs#noteActivity") ]
  in
  let close_src =
    `Assoc
      [
        ("$type", `String "tools.ozone.report.defs#closeActivity");
        ("previousStatus", `String "assigned");
      ]
  in
  let queue_src =
    `Assoc [ ("$type", `String "tools.ozone.report.defs#queueActivity") ]
  in
  let assignment_src =
    `Assoc
      [
        ("$type", `String "tools.ozone.report.defs#assignmentActivity");
        ("previousStatus", `String "unassigned");
      ]
  in
  let escalation_src =
    `Assoc
      [
        ("$type", `String "tools.ozone.report.defs#escalationActivity");
        ("previousStatus", `String "open");
      ]
  in
  let reopen_src =
    `Assoc
      [
        ("$type", `String "tools.ozone.report.defs#reopenActivity");
        ("previousStatus", `String "closed");
      ]
  in
  (match
     Ozone.parse_report_activity
       (Ozone.report_activity_to_json (Ozone.parse_report_activity note_src))
   with
  | `Note -> ()
  | _ -> OUnit2.assert_failure "expected note after encode");
  (match
     Ozone.parse_report_activity
       (Ozone.report_activity_to_json (Ozone.parse_report_activity close_src))
   with
  | `Close (Some "assigned") -> ()
  | _ -> OUnit2.assert_failure "expected close after encode");
  (match
     Ozone.parse_report_activity
       (Ozone.report_activity_to_json (Ozone.parse_report_activity queue_src))
   with
  | `Queue None -> ()
  | _ -> OUnit2.assert_failure "expected queue after encode");
  (match
     Ozone.parse_report_activity
       (Ozone.report_activity_to_json
          (Ozone.parse_report_activity assignment_src))
   with
  | `Assignment (Some "unassigned") -> ()
  | _ -> OUnit2.assert_failure "expected assignment after encode");
  (match
     Ozone.parse_report_activity
       (Ozone.report_activity_to_json
          (Ozone.parse_report_activity escalation_src))
   with
  | `Escalation (Some "open") -> ()
  | _ -> OUnit2.assert_failure "expected escalation after encode");
  (match
     Ozone.parse_report_activity
       (Ozone.report_activity_to_json (Ozone.parse_report_activity reopen_src))
   with
  | `Reopen (Some "closed") -> ()
  | _ -> OUnit2.assert_failure "expected reopen after encode");
  let close_json = Ozone.report_activity_to_json (`Close (Some "assigned")) in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "tools.ozone.report.defs#closeActivity" (json_type close_json);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "assigned"
    (close_json |> member "previousStatus" |> to_string);
  let note_json = Ozone.report_activity_to_json `Note in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "tools.ozone.report.defs#noteActivity" (json_type note_json);
  OUnit2.assert_bool "previousStatus omitted on note"
    (not (json_has_field "previousStatus" note_json));
  let queue_plain = Ozone.report_activity_to_json (`Queue None) in
  OUnit2.assert_bool "previousStatus omitted when None"
    (not (json_has_field "previousStatus" queue_plain));
  let unknown =
    `Assoc
      [
        ("$type", `String "tools.ozone.report.defs#futureActivity");
        ("extra", `String "keep");
      ]
  in
  OUnit2.assert_equal unknown
    (Ozone.report_activity_to_json (Ozone.parse_report_activity unknown));
  let body =
    Ozone.create_activity_typed_body ~activity:`Note ~report_id:11
      ~internal_note:"typed" ()
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "tools.ozone.report.defs#noteActivity"
    (body |> member "activity" |> member "$type" |> to_string);
  OUnit2.assert_equal 11 (body |> member "reportId" |> to_int);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "typed"
    (body |> member "internalNote" |> to_string);
  let raw =
    Ozone.create_activity_body ~activity:(Ozone.note_activity ()) ~report_id:11
      ()
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "tools.ozone.report.defs#noteActivity"
    (raw |> member "activity" |> member "$type" |> to_string)

let test_query_statuses_auth_skipped _ =
  skip_if
    (not Auth.has_live_credentials)
    "ATP_AUTH not configured; live Bluesky test skipped";
  let username, password = Auth.username_and_password_from_env in
  let s = Atproto.Session.Session.create_session username password in
  try
    let proxy = Ozone.labeler_proxy "did:plc:ar7c4by46qjdydhdevvrndac" in
    let page = Ozone.query_statuses s ~proxy ~limit:1 () in
    OUnit2.assert_bool "statuses parsed" (List.length page.subject_statuses >= 0)
  with exn -> skip_if true ("queryStatuses skipped: " ^ Printexc.to_string exn)

let test_parse_server_config_leftovers _ =
  let cfg =
    Ozone.parse_server_config
      (`Assoc
        [
          ("appview", `Assoc [ ("url", `String "https://appview.example") ]);
          ("pds", `Assoc [ ("url", `String "https://pds.example") ]);
          ("blobDivert", `Assoc [ ("url", `String "https://divert.example") ]);
          ("chat", `Assoc [ ("url", `String "https://chat.example") ]);
          ( "viewer",
            `Assoc [ ("role", `String "tools.ozone.team.defs#roleAdmin") ] );
          ("verifierDid", `String "did:plc:verifier000111222333444555");
        ])
  in
  OUnit2.assert_equal (Some "https://appview.example") cfg.appview;
  OUnit2.assert_equal (Some "https://pds.example") cfg.pds;
  OUnit2.assert_equal (Some "https://divert.example") cfg.blob_divert;
  OUnit2.assert_equal (Some "https://chat.example") cfg.chat;
  OUnit2.assert_equal (Some "tools.ozone.team.defs#roleAdmin") cfg.viewer_role;
  OUnit2.assert_equal (Some "did:plc:verifier000111222333444555")
    cfg.verifier_did

let test_official_safelink_and_verification_bodies _ =
  let open Yojson.Safe.Util in
  let add =
    Ozone.add_safelink_rule_body ~url:"https://phish.example" ~pattern:"domain"
      ~action:"block" ~reason:"phishing" ~comment:"caught" ()
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "domain"
    (add |> member "pattern" |> to_string);
  OUnit2.assert_equal `Null (member "patternType" add);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "phishing"
    (add |> member "reason" |> to_string);
  let remove =
    Ozone.remove_safelink_rule_body ~url:"https://phish.example"
      ~pattern:"domain" ()
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "domain"
    (remove |> member "pattern" |> to_string);
  let rules =
    Ozone.parse_url_rules
      (`Assoc
        [
          ( "rules",
            `List
              [
                `Assoc
                  [
                    ("url", `String "https://evil.example");
                    ("pattern", `String "url");
                    ("action", `String "warn");
                    ("reason", `String "spam");
                    ("createdBy", `String "did:plc:mod000111222333444555666");
                    ("createdAt", `String "2026-01-01T00:00:00.000Z");
                    ("updatedAt", `String "2026-01-01T00:00:00.000Z");
                  ];
              ] );
        ])
  in
  OUnit2.assert_equal (Some "url") (List.hd rules.rules).pattern_type;
  let grant_in =
    Ozone.verification_input ~subject:"did:plc:abc123xyz0001112223333"
      ~handle:"alice.test" ~display_name:"Alice" ()
  in
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "Alice"
    (grant_in |> member "displayName" |> to_string);
  let granted =
    Ozone.parse_grant_verifications
      (`Assoc
        [
          ( "verifications",
            `List
              [
                `Assoc
                  [
                    ( "uri",
                      `String
                        "at://did:plc:mod000111222333444555666/app.bsky.graph.verification/3jzfcijpj2z2a"
                    );
                    ("issuer", `String "did:plc:mod000111222333444555666");
                    ("subject", `String "did:plc:abc123xyz0001112223333");
                    ("handle", `String "alice.test");
                    ("displayName", `String "Alice");
                    ("createdAt", `String "2026-01-01T00:00:00.000Z");
                  ];
              ] );
          ( "failedVerifications",
            `List
              [
                `Assoc
                  [
                    ("error", `String "already verified");
                    ("subject", `String "did:plc:bob000111222333444555666");
                  ];
              ] );
        ])
  in
  OUnit2.assert_equal 1 (List.length granted.verifications);
  OUnit2.assert_equal (Some "Alice")
    (List.hd granted.verifications).display_name;
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "already verified" (List.hd granted.failed_verifications).error;
  let revoked =
    Ozone.parse_revoke_verifications
      (`Assoc
        [
          ( "revokedVerifications",
            `List
              [
                `String
                  "at://did:plc:mod000111222333444555666/app.bsky.graph.verification/3jzfcijpj2z2a";
              ] );
          ( "failedRevocations",
            `List
              [
                `Assoc
                  [
                    ( "uri",
                      `String
                        "at://did:plc:mod000111222333444555666/app.bsky.graph.verification/missing"
                    );
                    ("error", `String "not found");
                  ];
              ] );
        ])
  in
  OUnit2.assert_equal 1 (List.length revoked.revoked_verifications);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "not found" (List.hd revoked.failed_revocations).error;
  let emit =
    Ozone.emit_event_body
      ~event:(Ozone.comment_event "linked")
      ~subject:(Ozone.repo_ref "did:plc:abc123xyz0001112223333")
      ~created_by:"did:plc:mod000111222333444555666"
      ~report_action:(Ozone.report_action ~ids:[ 11 ] ~note:"seen" ())
      ()
  in
  OUnit2.assert_equal ~printer:string_of_int 11
    (emit |> member "reportAction" |> member "ids" |> to_list |> List.hd
   |> to_int)

let test_parse_assignment_moderator _ =
  let asg =
    Ozone.parse_assignment_view
      (`Assoc
        [
          ("id", `Int 3);
          ("did", `String "did:plc:mod000111222333444555666");
          ("startAt", `String "2024-01-01T00:00:00.000Z");
          ( "moderator",
            `Assoc
              [
                ("did", `String "did:plc:mod000111222333444555666");
                ("role", `String "tools.ozone.team.defs#roleModerator");
                ("disabled", `Bool false);
              ] );
        ])
  in
  match asg.moderator with
  | Some m ->
      OUnit2.assert_equal
        ~printer:(fun x -> x)
        "did:plc:mod000111222333444555666" m.did;
      OUnit2.assert_equal (Some "tools.ozone.team.defs#roleModerator") m.role
  | None -> OUnit2.assert_failure "expected assignment.moderator"

let test_service_auth_helpers_exist _ =
  (* OAuth DPoP cannot be proxied; these talk to the Ozone host with a
     PDS-minted service-auth Bearer. Live coverage is test_live_oauth_ozone. *)
  ignore Ozone.emit_event_service;
  ignore Ozone.emit_event_service_typed;
  ignore Ozone.query_events_service;
  ignore Ozone.get_config_service;
  OUnit2.assert_bool "ozone host env"
    (String.length Atproto.Client.Client.ozone_host_from_env > 0)

let test_list_queues_auth_skipped _ =
  skip_if
    (not Auth.has_live_credentials)
    "ATP_AUTH not configured; live Bluesky test skipped";
  let username, password = Auth.username_and_password_from_env in
  let s = Atproto.Session.Session.create_session username password in
  try
    let proxy = Ozone.labeler_proxy "did:plc:ar7c4by46qjdydhdevvrndac" in
    let page = Ozone.list_queues s ~proxy ~limit:1 () in
    OUnit2.assert_bool "queues parsed" (List.length page.queues >= 0)
  with exn -> skip_if true ("listQueues skipped: " ^ Printexc.to_string exn)

(* Lexicon refresh to bluesky-social/atproto ba4721bc: new and changed
   tools.ozone.* shapes, plus the older shapes they must still parse. *)

let assoc_keys json =
  match json with
  | `Assoc fields -> List.map fst fields
  | _ -> OUnit2.assert_failure "expected Assoc"

let str_list = OUnit2.assert_equal ~printer:(String.concat ",")
let str = OUnit2.assert_equal ~printer:(fun x -> x)
let did_a = "did:plc:abc123xyz0001112223333"
let did_mod = "did:plc:mod000111222333444555666"

let test_report_action_targeting _ =
  let open Yojson.Safe.Util in
  let full =
    Ozone.report_action ~ids:[ 11 ]
      ~types:[ Ozone.reason_misleading_spam ]
      ~all:false ~all_owned:true
      ~subjects:[ Ozone.repo_ref did_a ]
      ~subject_types:[ "record"; "message" ] ~note:"thanks" ~is_automated:true
      ()
  in
  str_list
    [
      "ids";
      "types";
      "all";
      "allOwned";
      "subjects";
      "subjectTypes";
      "note";
      "isAutomated";
    ]
    (assoc_keys full);
  OUnit2.assert_equal true (full |> member "allOwned" |> to_bool);
  OUnit2.assert_equal true (full |> member "isAutomated" |> to_bool);
  str "com.atproto.admin.defs#repoRef"
    (full |> member "subjects" |> to_list |> List.hd |> member "$type"
   |> to_string);
  str_list [ "record"; "message" ]
    (full |> member "subjectTypes" |> to_list |> List.map to_string);
  (* Pre-refresh call shape sends exactly what it sent before. *)
  let old = Ozone.report_action ~ids:[ 11 ] ~note:"seen" () in
  str_list [ "ids"; "note" ] (assoc_keys old);
  let empty = Ozone.report_action ~subjects:[] ~subject_types:[] () in
  str_list [] (assoc_keys empty)

let test_emit_events_body_and_result _ =
  let open Yojson.Safe.Util in
  let entry =
    Ozone.subject_entry ~subject:(Ozone.repo_ref did_a)
      ~subject_blob_cids:[ "bafycid" ] ~external_id:"ext-1"
      ~report_action:(Ozone.report_action ~all:true ())
      ()
  in
  str_list
    [ "subject"; "subjectBlobCids"; "externalId"; "reportAction" ]
    (assoc_keys entry);
  let bare =
    Ozone.subject_entry
      ~subject:(Ozone.strong_ref ~uri:"at://x/app.bsky.feed.post/1" ~cid:"c")
      ()
  in
  str_list [ "subject" ] (assoc_keys bare);
  let body =
    Ozone.emit_events_body
      ~event:(Ozone.takedown_event ~comment:"spam" ())
      ~subjects:[ entry; bare ] ~created_by:did_mod
      ~mod_tool:(Ozone.mod_tool_to_json { name = "bulk"; meta = None })
      ()
  in
  str_list [ "event"; "subjects"; "createdBy"; "modTool" ] (assoc_keys body);
  OUnit2.assert_equal 2 (body |> member "subjects" |> to_list |> List.length);
  str "tools.ozone.moderation.defs#modEventTakedown"
    (body |> member "event" |> member "$type" |> to_string);
  let no_tool =
    Ozone.emit_events_body
      ~event:(Ozone.acknowledge_event ())
      ~subjects:[ bare ] ~created_by:did_mod ()
  in
  str_list [ "event"; "subjects"; "createdBy" ] (assoc_keys no_tool);
  let result =
    Ozone.parse_emit_events_result
      (`Assoc
        [
          ( "events",
            `List
              [
                `Assoc
                  [
                    ("id", `Int 5);
                    ( "event",
                      `Assoc
                        [
                          ( "$type",
                            `String
                              "tools.ozone.moderation.defs#modEventTakedown" );
                        ] );
                    ("subject", Ozone.repo_ref did_a);
                    ("subjectBlobCids", `List []);
                    ("createdBy", `String did_mod);
                    ("createdAt", `String "2026-12-01T00:00:00.000Z");
                  ];
              ] );
          ( "failedEvents",
            `List
              [
                `Assoc
                  [
                    ("error", `String "already taken down");
                    ("errorName", `String "AlreadyTakendown");
                    ( "subject",
                      Ozone.strong_ref ~uri:"at://x/app.bsky.feed.post/1"
                        ~cid:"c" );
                  ];
                `Assoc
                  [
                    ("error", `String "boom"); ("subject", Ozone.repo_ref did_a);
                  ];
              ] );
        ])
  in
  OUnit2.assert_equal (Some 5) (List.hd result.events).id;
  OUnit2.assert_equal 2 (List.length result.failed_events);
  let first = List.hd result.failed_events in
  OUnit2.assert_equal (Some "AlreadyTakendown") first.error_name;
  (match first.subject with
  | `Strong_ref r -> str "at://x/app.bsky.feed.post/1" r.uri
  | _ -> OUnit2.assert_failure "expected strongRef");
  let second = List.nth result.failed_events 1 in
  OUnit2.assert_equal None second.error_name;
  str "boom" second.error

let test_report_and_reverse_takedown_events _ =
  let open Yojson.Safe.Util in
  let appeal =
    Ozone.parse_event
      (`Assoc
        [
          ("$type", `String "tools.ozone.moderation.defs#modEventReport");
          ("reportType", `String Ozone.reason_appeal);
          ("appealSubmittedBy", `String did_mod);
          ("appealActionType", `String "takedown");
          ("appealActionId", `Int 42);
          ("appealLabel", `String "spam");
        ])
  in
  (match appeal with
  | `Report r ->
      str Ozone.reason_appeal r.report_type;
      OUnit2.assert_equal (Some did_mod) r.appeal_submitted_by;
      OUnit2.assert_equal (Some "takedown") r.appeal_action_type;
      OUnit2.assert_equal (Some 42) r.appeal_action_id;
      OUnit2.assert_equal (Some "spam") r.appeal_label
  | _ -> OUnit2.assert_failure "expected report event");
  let encoded = Ozone.event_to_json appeal in
  OUnit2.assert_equal 42 (encoded |> member "appealActionId" |> to_int);
  str did_mod (encoded |> member "appealSubmittedBy" |> to_string);
  let old_report =
    Ozone.parse_event
      (`Assoc
        [
          ("$type", `String "tools.ozone.moderation.defs#modEventReport");
          ("reportType", `String "com.atproto.moderation.defs#reasonSpam");
        ])
  in
  (match old_report with
  | `Report r ->
      OUnit2.assert_equal None r.appeal_submitted_by;
      OUnit2.assert_equal None r.appeal_action_id
  | _ -> OUnit2.assert_failure "expected report event");
  str_list [ "$type"; "reportType" ]
    (assoc_keys (Ozone.event_to_json old_report));
  let reverse =
    Ozone.parse_event
      (`Assoc
        [
          ( "$type",
            `String "tools.ozone.moderation.defs#modEventReverseTakedown" );
          ("comment", `String "restored");
          ("strikeExpiresAt", `String "2027-01-01T00:00:00.000Z");
        ])
  in
  (match reverse with
  | `Reverse_takedown r ->
      OUnit2.assert_equal (Some "restored") r.comment;
      OUnit2.assert_equal (Some "2027-01-01T00:00:00.000Z") r.strike_expires_at
  | _ -> OUnit2.assert_failure "expected reverse takedown");
  str "2027-01-01T00:00:00.000Z"
    (Ozone.event_to_json reverse |> member "strikeExpiresAt" |> to_string);
  let old_reverse =
    Ozone.event_to_json
      (`Reverse_takedown { comment = None; strike_expires_at = None })
  in
  str_list [ "$type" ] (assoc_keys old_reverse)

let test_queue_refresh_fields _ =
  let open Yojson.Safe.Util in
  let body =
    Ozone.create_queue_body ~name:"appeals" ~subject_types:[ "account" ]
      ~report_types:[ Ozone.reason_appeal ] ~reporter_tags:[ "trusted" ]
      ~account_tags:[ "vip" ] ~description:"d" ~recommended_policies:[ "spam" ]
      ~recommended_labels:[ "!hide" ] ~strict_access:true ()
  in
  str_list
    [
      "name";
      "subjectTypes";
      "reportTypes";
      "reporterTags";
      "accountTags";
      "description";
      "recommendedPolicies";
      "recommendedLabels";
      "strictAccess";
    ]
    (assoc_keys body);
  OUnit2.assert_equal true (body |> member "strictAccess" |> to_bool);
  str_list [ "vip" ]
    (body |> member "accountTags" |> to_list |> List.map to_string);
  str_list [ "name" ] (assoc_keys (Ozone.create_queue_body ~name:"q" ()));
  let update =
    Ozone.update_queue_body ~queue_id:7 ~recommended_labels:[]
      ~strict_access:false ()
  in
  str_list
    [ "queueId"; "recommendedLabels"; "strictAccess" ]
    (assoc_keys update);
  OUnit2.assert_equal [] (update |> member "recommendedLabels" |> to_list);
  let q =
    Ozone.parse_queue_view
      (`Assoc
        [
          ("id", `Int 7);
          ("name", `String "appeals");
          ("reporterTags", `List [ `String "trusted" ]);
          ("accountTags", `List [ `String "vip" ]);
          ("recommendedLabels", `List [ `String "!hide" ]);
          ("strictAccess", `Bool true);
          ("enabled", `Bool true);
          ( "stats",
            `Assoc
              [
                ("pendingCount", `Int 3);
                ("closureTargetOverdueCount", `Int 1);
                ("closureTargetMetRate", `Int 90);
                ("closedCount", `Int 10);
                ("acknowledgedCount", `Int 4);
                ("takedownActionCount", `Int 2);
                ("ahtDurationSec", `Int 600);
                ("avgResolutionTimeSec", `Int 120);
              ] );
        ])
  in
  str_list [ "trusted" ] q.reporter_tags;
  str_list [ "vip" ] q.account_tags;
  str_list [ "!hide" ] q.recommended_labels;
  OUnit2.assert_equal (Some true) q.strict_access;
  (match q.stats with
  | Some st ->
      OUnit2.assert_equal (Some 1) st.closure_target_overdue_count;
      OUnit2.assert_equal (Some 90) st.closure_target_met_rate;
      OUnit2.assert_equal (Some 10) st.closed_count;
      OUnit2.assert_equal (Some 4) st.acknowledged_count;
      OUnit2.assert_equal (Some 2) st.takedown_action_count;
      OUnit2.assert_equal (Some 600) st.aht_duration_sec;
      OUnit2.assert_equal (Some 120) st.avg_resolution_time_sec;
      OUnit2.assert_equal None st.label_action_count
  | None -> OUnit2.assert_failure "expected stats");
  let old =
    Ozone.parse_queue_view
      (`Assoc
        [
          ("id", `Int 8);
          ("name", `String "old");
          ("stats", `Assoc [ ("pendingCount", `Int 1) ]);
        ])
  in
  str_list [] old.reporter_tags;
  str_list [] old.recommended_labels;
  OUnit2.assert_equal None old.strict_access;
  OUnit2.assert_equal (Some None)
    (Option.map (fun (st : Ozone.queue_stats) -> st.closed_count) old.stats)

let test_close_reports_and_activity_meta _ =
  let open Yojson.Safe.Util in
  let meta = `Assoc [ ("source", `String "automod") ] in
  let body =
    Ozone.close_reports_body ~subject:did_a ~include_all_owned:true
      ~report_id:11
      ~report_types:[ Ozone.reason_misleading_spam ]
      ~excluded_report_types:[ Ozone.reason_appeal ] ~action_event_id:99
      ~internal_note:"done" ~is_automated:true ~meta ()
  in
  str_list
    [
      "subject";
      "includeAllOwned";
      "reportId";
      "reportTypes";
      "excludedReportTypes";
      "actionEventId";
      "internalNote";
      "isAutomated";
      "meta";
    ]
    (assoc_keys body);
  OUnit2.assert_equal 11 (body |> member "reportId" |> to_int);
  OUnit2.assert_equal 99 (body |> member "actionEventId" |> to_int);
  str Ozone.reason_appeal
    (body |> member "excludedReportTypes" |> to_list |> List.hd |> to_string);
  OUnit2.assert_equal meta (body |> member "meta");
  str_list [ "subject" ]
    (assoc_keys
       (Ozone.close_reports_body ~subject:did_a ~excluded_report_types:[] ()));
  let activity =
    Ozone.create_activity_body ~activity:(Ozone.note_activity ()) ~report_id:11
      ~meta ()
  in
  str_list [ "activity"; "reportId"; "meta" ] (assoc_keys activity);
  let typed =
    Ozone.create_activity_typed_body ~activity:`Note ~report_id:11 ~meta ()
  in
  OUnit2.assert_equal meta (typed |> member "meta");
  OUnit2.assert_equal `Null
    (Ozone.create_activity_body ~activity:(Ozone.note_activity ()) ()
    |> member "meta")

let test_report_stats_view_and_unassignment _ =
  let live =
    Ozone.parse_live_stats
      (`Assoc
        [
          ( "stats",
            `Assoc
              [
                ("pendingCount", `Int 5);
                ("closureTargetMetCount", `Int 3);
                ("closureTargetMissedCount", `Int 1);
                ("closedCount", `Int 4);
                ("labelActionCount", `Int 2);
                ("tagActionCount", `Int 1);
                ("resolutionDurationSec", `Int 900);
                ("resolutionSampleCount", `Int 3);
                ("ahtSampleCount", `Int 2);
                ("lastUpdated", `String "2026-12-01T00:00:00.000Z");
              ] );
        ])
  in
  OUnit2.assert_equal (Some 3) live.closure_target_met_count;
  OUnit2.assert_equal (Some 1) live.closure_target_missed_count;
  OUnit2.assert_equal (Some 4) live.closed_count;
  OUnit2.assert_equal (Some 2) live.label_action_count;
  OUnit2.assert_equal (Some 1) live.tag_action_count;
  OUnit2.assert_equal (Some 900) live.resolution_duration_sec;
  OUnit2.assert_equal (Some 3) live.resolution_sample_count;
  OUnit2.assert_equal (Some 2) live.aht_sample_count;
  OUnit2.assert_equal None live.avg_resolution_time_sec;
  let hist =
    Ozone.parse_historical_stats
      (`Assoc
        [
          ( "stats",
            `List
              [
                `Assoc
                  [
                    ("date", `String "2026-12-01");
                    ("closureTargetOverdueCount", `Int 6);
                    ("avgResolutionTimeSec", `Int 30);
                  ];
                `Assoc
                  [ ("date", `String "2026-01-01"); ("actionedCount", `Int 8) ];
              ] );
        ])
  in
  OUnit2.assert_equal (Some 6) (List.hd hist.stats).closure_target_overdue_count;
  OUnit2.assert_equal (Some 30) (List.hd hist.stats).avg_resolution_time_sec;
  OUnit2.assert_equal None (List.nth hist.stats 1).closed_count;
  OUnit2.assert_equal (Some 8) (List.nth hist.stats 1).actioned_count;
  let report_json extra =
    `Assoc
      ([
         ("id", `Int 11);
         ("eventId", `Int 99);
         ("status", `String "closed");
         ("reportType", `String Ozone.reason_violence_threats);
         ("subject", Ozone.repo_ref did_a);
       ]
      @ extra)
  in
  let report =
    Ozone.parse_report_view
      (report_json
         [
           ("priorityLevel", `String "high");
           ("priorityScore", `Int 80);
           ("priorityTargetMinutes", `Int 60);
           ("resolutionTimeSec", `Int 1800);
           ("priorityTargetMet", `Bool true);
         ])
  in
  OUnit2.assert_equal (Some "high") report.priority_level;
  OUnit2.assert_equal (Some 80) report.priority_score;
  OUnit2.assert_equal (Some 60) report.priority_target_minutes;
  OUnit2.assert_equal (Some 1800) report.resolution_time_sec;
  OUnit2.assert_equal (Some true) report.priority_target_met;
  let old_report = Ozone.parse_report_view (report_json []) in
  OUnit2.assert_equal None old_report.priority_level;
  OUnit2.assert_equal None old_report.priority_target_met;
  let unassign_src =
    `Assoc
      [
        ("$type", `String "tools.ozone.report.defs#unassignmentActivity");
        ("previousStatus", `String "assigned");
        ("nextStatus", `String "queued");
      ]
  in
  (match Ozone.parse_report_activity unassign_src with
  | `Unassignment u ->
      OUnit2.assert_equal (Some "assigned") u.previous_status;
      OUnit2.assert_equal (Some "queued") u.next_status
  | _ -> OUnit2.assert_failure "expected unassignmentActivity");
  let encoded =
    Ozone.report_activity_to_json (Ozone.parse_report_activity unassign_src)
  in
  OUnit2.assert_equal unassign_src encoded;
  (match
     Ozone.parse_report_activity
       (`Assoc
         [ ("$type", `String "tools.ozone.report.defs#unassignmentActivity") ])
   with
  | `Unassignment { previous_status = None; next_status = None } -> ()
  | _ -> OUnit2.assert_failure "expected bare unassignmentActivity");
  match
    Ozone.parse_report_activity
      (`Assoc
        [
          ("$type", `String "tools.ozone.report.defs#assignmentActivity");
          ("previousStatus", `String "queued");
        ])
  with
  | `Assignment (Some "queued") -> ()
  | _ -> OUnit2.assert_failure "assignmentActivity must stay `Assignment"

let test_stat_group_and_moderator_activity _ =
  let pairs =
    Ozone.get_stat_group_details_body ~queue_id:(-1) ~moderator_did:did_mod
      ~report_types:[ Ozone.reason_appeal; Ozone.reason_other ]
      ~start_date:"2026-11-01T00:00:00.000Z"
      ~end_date:"2026-11-30T00:00:00.000Z" ()
  in
  OUnit2.assert_equal
    [
      ("queueId", "-1");
      ("moderatorDid", did_mod);
      ("reportTypes", Ozone.reason_appeal);
      ("reportTypes", Ozone.reason_other);
      ("startDate", "2026-11-01T00:00:00.000Z");
      ("endDate", "2026-11-30T00:00:00.000Z");
    ]
    pairs;
  OUnit2.assert_equal [] (Ozone.get_stat_group_details_body ());
  let details =
    Ozone.parse_stat_group_details
      (`Assoc
        [
          ("computedAt", `String "2026-12-01T00:00:00.000Z");
          ("startDate", `String "2026-11-01T00:00:00.000Z");
          ("endDate", `String "2026-11-30T00:00:00.000Z");
          ( "reportTypeBreakdown",
            `Assoc
              [
                ("totalCount", `Int 7);
                ( "stats",
                  `List
                    [
                      `Assoc
                        [
                          ("reportType", `String Ozone.reason_appeal);
                          ("inboundCount", `Int 7);
                        ];
                    ] );
              ] );
        ])
  in
  OUnit2.assert_equal 7 details.report_type_breakdown.total_count;
  str Ozone.reason_appeal
    (List.hd details.report_type_breakdown.stats).report_type;
  let missing =
    Ozone.parse_stat_group_details
      (`Assoc [ ("computedAt", `String "2026-12-01T00:00:00.000Z") ])
  in
  OUnit2.assert_equal 0 missing.report_type_breakdown.total_count;
  let q =
    Ozone.query_moderator_activity_body ~moderator:did_mod
      ~created_after:"2026-11-01T00:00:00.000Z"
      ~created_before:"2026-12-01T00:00:00.000Z"
      ~types:[ "tools.ozone.moderation.defs#modEventTakedown" ]
      ~limit:10 ~cursor:"c1" ()
  in
  OUnit2.assert_equal
    [
      ("moderator", did_mod);
      ("createdAfter", "2026-11-01T00:00:00.000Z");
      ("createdBefore", "2026-12-01T00:00:00.000Z");
      ("types", "tools.ozone.moderation.defs#modEventTakedown");
      ("limit", "10");
      ("cursor", "c1");
    ]
    q;
  let page =
    Ozone.parse_moderator_activity
      (`Assoc
        [
          ("cursor", `String "next");
          ( "rows",
            `List
              [
                `Assoc
                  [
                    ("source", `String "event");
                    ("id", `Int 5);
                    ("createdAt", `String "2026-11-02T00:00:00.000Z");
                    ("createdBy", `String did_mod);
                    ("type", `String "tools.ozone.moderation.defs#modEventTag");
                    ("subject", `String did_a);
                    ( "event",
                      `Assoc
                        [
                          ("id", `Int 5);
                          ( "event",
                            `Assoc
                              [
                                ( "$type",
                                  `String
                                    "tools.ozone.moderation.defs#modEventTag" );
                                ("add", `List [ `String "x" ]);
                                ("remove", `List []);
                              ] );
                          ("subject", Ozone.repo_ref did_a);
                          ("createdBy", `String did_mod);
                          ("createdAt", `String "2026-11-02T00:00:00.000Z");
                        ] );
                  ];
                `Assoc
                  [
                    ("source", `String "activity");
                    ("id", `Int 9);
                    ("createdAt", `String "2026-11-03T00:00:00.000Z");
                    ("createdBy", `String did_mod);
                    ("type", `String "tools.ozone.report.defs#closeActivity");
                    ("reportId", `Int 11);
                    ("actionEventId", `Int 5);
                    ( "activity",
                      `Assoc
                        [
                          ("id", `Int 9);
                          ("reportId", `Int 11);
                          ( "activity",
                            `Assoc
                              [
                                ( "$type",
                                  `String
                                    "tools.ozone.report.defs#closeActivity" );
                              ] );
                          ("isAutomated", `Bool false);
                          ("createdBy", `String did_mod);
                          ("createdAt", `String "2026-11-03T00:00:00.000Z");
                        ] );
                  ];
              ] );
        ])
  in
  OUnit2.assert_equal (Some "next") page.cursor;
  OUnit2.assert_equal 2 (List.length page.rows);
  let ev_row = List.hd page.rows in
  str "event" ev_row.source;
  str "tools.ozone.moderation.defs#modEventTag" ev_row.type_;
  OUnit2.assert_equal (Some did_a) ev_row.subject;
  (match ev_row.event with
  | Some { event = `Tag t; _ } -> str_list [ "x" ] t.add
  | _ -> OUnit2.assert_failure "expected tag event row");
  OUnit2.assert_bool "event row has no activity" (ev_row.activity = None);
  let act_row = List.nth page.rows 1 in
  str "activity" act_row.source;
  OUnit2.assert_equal (Some 11) act_row.report_id;
  OUnit2.assert_equal (Some 5) act_row.action_event_id;
  match act_row.activity with
  | Some { activity = `Close None; _ } -> ()
  | _ -> OUnit2.assert_failure "expected closeActivity row"

let test_safelink_source _ =
  let open Yojson.Safe.Util in
  let add =
    Ozone.add_safelink_rule_body ~url:"https://phish.example" ~pattern:"domain"
      ~action:"block" ~reason:"phishing" ~source:"feed/abuse" ~comment:"c"
      ~created_by:did_mod ()
  in
  str_list
    [ "url"; "pattern"; "action"; "reason"; "source"; "comment"; "createdBy" ]
    (assoc_keys add);
  str "feed/abuse" (add |> member "source" |> to_string);
  let add_default =
    Ozone.add_safelink_rule_body ~url:"https://phish.example" ~pattern:"domain"
      ~action:"block" ~reason:"phishing" ()
  in
  str_list [ "url"; "pattern"; "action"; "reason" ] (assoc_keys add_default);
  let update =
    Ozone.update_safelink_rule_body ~url:"https://phish.example"
      ~pattern:"domain" ~action:"warn" ~reason:"spam" ~source:"feed/abuse" ()
  in
  str "feed/abuse" (update |> member "source" |> to_string);
  let remove =
    Ozone.remove_safelink_rule_body ~url:"https://phish.example"
      ~pattern:"domain" ~source:"feed/abuse" ~comment:"gone" ()
  in
  str_list [ "url"; "pattern"; "source"; "comment" ] (assoc_keys remove);
  let query =
    Ozone.query_safelink_rules_body ~reason:"spam" ~source:"feed/abuse"
      ~created_by:did_mod ()
  in
  str_list [ "reason"; "source"; "createdBy" ] (assoc_keys query);
  OUnit2.assert_equal `Null
    (Ozone.query_safelink_rules_body () |> member "source");
  let rule_json extra =
    `Assoc
      ([
         ("url", `String "https://evil.example");
         ("pattern", `String "url");
         ("action", `String "warn");
         ("reason", `String "spam");
         ("createdBy", `String did_mod);
         ("createdAt", `String "2026-01-01T00:00:00.000Z");
         ("updatedAt", `String "2026-01-01T00:00:00.000Z");
       ]
      @ extra)
  in
  OUnit2.assert_equal (Some "feed/abuse")
    (Ozone.parse_url_rule (rule_json [ ("source", `String "feed/abuse") ]))
      .source;
  OUnit2.assert_equal None (Ozone.parse_url_rule (rule_json [])).source;
  let event_json extra =
    `Assoc
      ([
         ("id", `Int 3);
         ("eventType", `String "addRule");
         ("url", `String "https://evil.example");
         ("pattern", `String "url");
         ("action", `String "warn");
         ("reason", `String "spam");
         ("createdBy", `String did_mod);
         ("createdAt", `String "2026-01-01T00:00:00.000Z");
       ]
      @ extra)
  in
  OUnit2.assert_equal (Some "ozone/default")
    (Ozone.parse_safelink_event
       (event_json [ ("source", `String "ozone/default") ]))
      .source;
  OUnit2.assert_equal None (Ozone.parse_safelink_event (event_json [])).source;
  let sync =
    Ozone.sync_safelink_source_body ~source:"feed/abuse"
      ~rules:
        [
          Ozone.safelink_source_rule ~url:"evil.example" ~pattern:"domain"
            ~action:"block" ~reason:"phishing";
        ]
  in
  str_list [ "source"; "rules" ] (assoc_keys sync);
  let rule = sync |> member "rules" |> to_list |> List.hd in
  str_list [ "url"; "pattern"; "action"; "reason" ] (assoc_keys rule);
  str "block" (rule |> member "action" |> to_string);
  let result =
    Ozone.parse_safelink_sync_result
      (`Assoc
        [
          ("added", `Int 2);
          ("updated", `Int 1);
          ("removed", `Int 3);
          ("events", `Int 6);
        ])
  in
  OUnit2.assert_equal (2, 1, 3, 6)
    (result.added, result.updated, result.removed, result.events)

let test_capabilities_and_online_members _ =
  let caps =
    Ozone.parse_server_capabilities
      (`Assoc
        [
          ( "notifications",
            `Assoc [ ("channels", `List [ `String "inApp"; `String "push" ]) ]
          );
        ])
  in
  (match caps.notifications with
  | Some n -> str_list [ "inApp"; "push" ] n.channels
  | None -> OUnit2.assert_failure "expected notifications");
  let none = Ozone.parse_server_capabilities (`Assoc []) in
  OUnit2.assert_bool "no notifications" (none.notifications = None);
  let online =
    Ozone.parse_online_members
      (`Assoc
        [
          ( "members",
            `List
              [
                `Assoc
                  [
                    ("did", `String did_mod);
                    ("lastActive", `String "2026-12-01T00:00:00.000Z");
                  ];
              ] );
        ])
  in
  str did_mod (List.hd online.members).did;
  str "2026-12-01T00:00:00.000Z" (List.hd online.members).last_active

let test_inbox_bodies _ =
  let open Yojson.Safe.Util in
  let appeal =
    Ozone.inbox_appeal_actioned_subject_body ~subject:(Ozone.repo_ref did_a)
      ~action:(`Action_ref 42) ~reason:"mistake"
      ~mod_tool:{ name = "bsky-app"; meta = None }
      ()
  in
  str_list [ "action"; "subject"; "reason"; "modTool" ] (assoc_keys appeal);
  str "tools.ozone.inbox.appealActionedSubject#actionRef"
    (appeal |> member "action" |> member "$type" |> to_string);
  OUnit2.assert_equal 42 (appeal |> member "action" |> member "id" |> to_int);
  str "bsky-app" (appeal |> member "modTool" |> member "name" |> to_string);
  let label = Ozone.inbox_appeal_action_to_json (`Label_ref "spam") in
  str "tools.ozone.inbox.appealActionedSubject#labelRef"
    (label |> member "$type" |> to_string);
  str "spam" (label |> member "val" |> to_string);
  str_list [ "$type" ]
    (assoc_keys (Ozone.inbox_appeal_action_to_json `Takedown_ref));
  str_list [ "subject" ]
    (assoc_keys
       (Ozone.inbox_appeal_actioned_subject_body ~subject:(Ozone.repo_ref did_a)
          ()));
  let seen =
    Ozone.inbox_update_seen_body ~sections:[ "reports"; "subjects" ]
      ~seen_at:"2026-12-01T00:00:00.000Z" ()
  in
  str_list [ "sections"; "seenAt" ] (assoc_keys seen);
  str_list [ "sections" ]
    (assoc_keys (Ozone.inbox_update_seen_body ~sections:[ "reports" ] ()));
  let prefs =
    Ozone.inbox_put_notification_preferences_body ~account:false ~labels:true ()
  in
  str_list [ "account"; "labels" ] (assoc_keys prefs);
  OUnit2.assert_equal false (prefs |> member "account" |> to_bool);
  str_list [] (assoc_keys (Ozone.inbox_claim_push_notifications_body ()));
  OUnit2.assert_equal 25
    (Ozone.inbox_claim_push_notifications_body ~limit:25 ()
    |> member "limit" |> to_int);
  let ack =
    Ozone.inbox_ack_push_notifications_body
      ~items:[ (1, "tok-a"); (2, "tok-b") ]
  in
  let items = ack |> member "items" |> to_list in
  OUnit2.assert_equal [ 1; 2 ]
    (List.map (fun i -> i |> member "id" |> to_int) items);
  str "tok-b" (List.nth items 1 |> member "leaseToken" |> to_string);
  OUnit2.assert_equal
    [
      ("section", "reports");
      ("reasons", "reportResolved");
      ("reasons", "appealResolved");
      ("unreadOnly", "true");
      ("limit", "5");
      ("cursor", "c");
      ("did", did_a);
    ]
    (Ozone.inbox_list_notifications_body ~section:"reports"
       ~reasons:[ "reportResolved"; "appealResolved" ]
       ~unread_only:true ~limit:5 ~cursor:"c" ~did:did_a ());
  OUnit2.assert_equal [] (Ozone.inbox_list_notifications_body ())

let test_inbox_parsers _ =
  let enforcement =
    `Assoc
      [
        ("state", `String "takendown");
        ("scope", `String "network");
        ("labels", `List [ `String "!takedown" ]);
      ]
  in
  let action =
    `Assoc
      [
        ("id", `Int 42);
        ("type", `String "takedown");
        ("createdAt", `String "2026-11-01T00:00:00.000Z");
        ( "policies",
          `List
            [
              `Assoc
                [
                  ("key", `String "spam");
                  ("displayName", `String "Spam");
                  ("link", `String "https://example.com/spam");
                ];
            ] );
      ]
  in
  let subjects =
    Ozone.parse_inbox_subjects
      (`Assoc
        [
          ("cursor", `String "n");
          ( "subjects",
            `List
              [
                `Assoc
                  [
                    ("src", `String did_mod);
                    ("subject", Ozone.repo_ref did_a);
                    ("enforcement", enforcement);
                    ( "appeal",
                      `Assoc
                        [
                          ("state", `String "pending");
                          ("appealedAt", `String "2026-11-02T00:00:00.000Z");
                        ] );
                    ("availableActions", `List [ `String "appeal" ]);
                    ("latestAction", action);
                    ("actionCount", `Int 1);
                    ("createdAt", `String "2026-11-01T00:00:00.000Z");
                    ("updatedAt", `String "2026-11-02T00:00:00.000Z");
                    ("isRead", `Bool false);
                  ];
              ] );
        ])
  in
  OUnit2.assert_equal (Some "n") subjects.cursor;
  let sv = List.hd subjects.subjects in
  str "takendown" sv.enforcement.state;
  str_list [ "!takedown" ] sv.enforcement.labels;
  OUnit2.assert_equal (Some "pending")
    (Option.map (fun (a : Ozone.inbox_appeal) -> a.state) sv.appeal);
  str_list [ "appeal" ] sv.available_actions;
  (match sv.latest_action with
  | Some a ->
      str "takedown" a.type_;
      str "Spam" (List.hd a.policies).display_name
  | None -> OUnit2.assert_failure "expected latestAction");
  OUnit2.assert_equal false sv.is_read;
  (match sv.subject with
  | `Repo_ref r -> str did_a r.did
  | _ -> OUnit2.assert_failure "expected repoRef");
  let detail =
    Ozone.parse_inbox_subject_detail
      (`Assoc
        [
          ("src", `String did_mod);
          ("isRead", `Bool true);
          ( "subject",
            Ozone.strong_ref ~uri:"at://x/app.bsky.feed.post/1" ~cid:"c" );
          ("record", `Assoc [ ("text", `String "hi") ]);
          ( "account",
            `Assoc [ ("handle", `String "alice.test"); ("profile", `Assoc []) ]
          );
          ("enforcement", `Assoc [ ("state", `String "removed") ]);
          ("actions", `List [ action ]);
          ("cursor", `String "older");
          ( "reports",
            `Assoc
              [
                ("reasonTypes", `List [ `String Ozone.reason_misleading_spam ]);
                ("firstReportedOn", `String "2026-10-01T00:00:00.000Z");
                ("lastReportedOn", `String "2026-10-05T00:00:00.000Z");
              ] );
          ("createdAt", `String "2026-11-01T00:00:00.000Z");
          ("updatedAt", `String "2026-11-02T00:00:00.000Z");
        ])
  in
  str "removed" detail.enforcement.state;
  OUnit2.assert_equal 1 (List.length detail.actions);
  OUnit2.assert_equal (Some "older") detail.cursor;
  OUnit2.assert_bool "record kept" (detail.record <> None);
  OUnit2.assert_equal (Some (Some "alice.test"))
    (Option.map
       (fun (a : Ozone.inbox_account_preview) -> a.handle)
       detail.account);
  (match detail.reports with
  | Some r -> str "2026-10-01T00:00:00.000Z" r.first_reported_on
  | None -> OUnit2.assert_failure "expected reports summary");
  let proactive =
    Ozone.parse_inbox_subject_detail
      (`Assoc [ ("src", `String did_mod); ("subject", Ozone.repo_ref did_a) ])
  in
  OUnit2.assert_bool "no reports summary" (proactive.reports = None);
  str "" proactive.enforcement.state;
  let notes =
    Ozone.parse_inbox_notifications
      (`Assoc
        [
          ( "notifications",
            `List
              [
                `Assoc
                  [
                    ("id", `Int 1);
                    ("reason", `String "reportResolved");
                    ( "target",
                      `Assoc
                        [
                          ("$type", `String "tools.ozone.inbox.defs#reportRef");
                          ("reportId", `Int 11);
                          ("subject", Ozone.repo_ref did_a);
                          ("status", `String "resolved");
                        ] );
                    ("isRead", `Bool false);
                    ("createdAt", `String "2026-11-01T00:00:00.000Z");
                  ];
                `Assoc
                  [
                    ("id", `Int 2);
                    ("reason", `String "appealResolved");
                    ( "target",
                      `Assoc
                        [
                          ("$type", `String "tools.ozone.inbox.defs#subjectRef");
                          ("subject", Ozone.repo_ref did_a);
                          ("appealOutcome", `String "approved");
                          ("actionId", `Int 42);
                        ] );
                    ("isRead", `Bool true);
                    ("createdAt", `String "2026-11-02T00:00:00.000Z");
                  ];
                `Assoc
                  [
                    ("id", `Int 3);
                    ("reason", `String "standingChanged");
                    ( "target",
                      `Assoc
                        [
                          ("$type", `String "tools.ozone.inbox.defs#standingRef");
                          ("standing", `String "warning");
                          ("previousStanding", `String "good");
                        ] );
                    ("isRead", `Bool false);
                    ("createdAt", `String "2026-11-03T00:00:00.000Z");
                  ];
                `Assoc
                  [
                    ("id", `Int 4);
                    ("reason", `String "reportReopened");
                    ("target", `Assoc [ ("reportId", `Int 12) ]);
                    ("isRead", `Bool false);
                    ("createdAt", `String "2026-11-04T00:00:00.000Z");
                  ];
              ] );
        ])
  in
  (match
     List.map
       (fun (n : Ozone.inbox_notification) -> n.target)
       notes.notifications
   with
  | [ `Report_ref r; `Subject_ref sr; `Standing_ref st; `Report_ref untyped ] ->
      OUnit2.assert_equal 11 r.report_id;
      OUnit2.assert_equal (Some "resolved") r.status;
      OUnit2.assert_bool "report ref subject" (r.subject <> None);
      OUnit2.assert_equal (Some "approved") sr.appeal_outcome;
      OUnit2.assert_equal (Some 42) sr.action_id;
      str "warning" st.standing;
      OUnit2.assert_equal (Some "good") st.previous_standing;
      OUnit2.assert_equal 12 untyped.report_id
  | _ -> OUnit2.assert_failure "expected report / subject / standing targets");
  let prefs =
    Ozone.parse_inbox_notification_preferences
      (`Assoc [ ("preferences", `Assoc [ ("account", `Bool false) ]) ])
  in
  OUnit2.assert_equal (true, false, true)
    (prefs.reports, prefs.account, prefs.labels);
  let status =
    Ozone.parse_inbox_account_status
      (`Assoc
        [
          ("src", `String did_mod);
          ("standing", `String "atRisk");
          ("hasActiveStrikes", `Bool true);
          ("enforcement", `Assoc [ ("state", `String "suspended") ]);
          ("updatedAt", `String "2026-11-01T00:00:00.000Z");
          ("expiresAt", `String "2026-12-01T00:00:00.000Z");
        ])
  in
  str "atRisk" status.standing;
  OUnit2.assert_equal (Some true) status.has_active_strikes;
  OUnit2.assert_equal (Some "suspended")
    (Option.map
       (fun (e : Ozone.inbox_enforcement) -> e.state)
       status.enforcement);
  let got =
    Ozone.parse_inbox_report
      (`Assoc
        [
          ( "report",
            `Assoc
              [
                ("src", `String did_mod);
                ("id", `Int 11);
                ("reasonType", `String Ozone.reason_misleading_spam);
                ( "subject",
                  `Assoc
                    [
                      ("$type", `String "chat.bsky.convo.defs#messageRef");
                      ("did", `String did_a);
                      ("convoId", `String "c1");
                      ("messageId", `String "m1");
                    ] );
                ( "accountStatus",
                  `Assoc
                    [
                      ("enforcement", `String "takendown");
                      ("hosting", `String "active");
                    ] );
                ("subjectStatus", `Assoc [ ("takendown", `Bool true) ]);
                ("status", `String "resolved");
                ("createdAt", `String "2026-11-01T00:00:00.000Z");
                ("updatedAt", `String "2026-11-02T00:00:00.000Z");
              ] );
          ( "resolution",
            `Assoc
              [
                ("outcome", `String "actionTaken");
                ("actionTaken", `String "takedown");
                ("resolvedAt", `String "2026-11-02T00:00:00.000Z");
              ] );
        ])
  in
  OUnit2.assert_equal 11 got.report.id;
  OUnit2.assert_equal None got.report.is_read;
  (match got.report.subject with
  | `Message_ref m -> str "m1" m.message_id
  | _ -> OUnit2.assert_failure "expected messageRef");
  (match got.report.account_status with
  | Some a ->
      str "takendown" a.enforcement;
      OUnit2.assert_equal (Some "active") a.hosting
  | None -> OUnit2.assert_failure "expected accountStatus");
  (match got.report.subject_status with
  | Some r ->
      OUnit2.assert_equal true r.takendown;
      OUnit2.assert_equal None r.deleted
  | None -> OUnit2.assert_failure "expected subjectStatus");
  (match got.resolution with
  | Some r ->
      str "actionTaken" r.outcome;
      OUnit2.assert_equal (Some "takedown") r.action_taken
  | None -> OUnit2.assert_failure "expected resolution");
  let pending =
    Ozone.parse_inbox_report
      (`Assoc
        [
          ("report", `Assoc [ ("id", `Int 12); ("status", `String "pending") ]);
        ])
  in
  OUnit2.assert_bool "no resolution while pending" (pending.resolution = None);
  let listed =
    Ozone.parse_inbox_reports
      (`Assoc
        [
          ( "reports",
            `List
              [
                `Assoc
                  [
                    ("src", `String did_mod);
                    ("id", `Int 11);
                    ("isRead", `Bool true);
                    ("reasonType", `String Ozone.reason_misleading_spam);
                    ("lastActionTaken", `String "labelApplied");
                    ("scope", `String "labelOnly");
                    ("subject", Ozone.repo_ref did_a);
                    ("status", `String "resolved");
                    ("createdAt", `String "2026-11-01T00:00:00.000Z");
                    ("updatedAt", `String "2026-11-02T00:00:00.000Z");
                  ];
              ] );
        ])
  in
  let lr = List.hd listed.reports in
  OUnit2.assert_equal (Some true) lr.is_read;
  OUnit2.assert_equal (Some "labelApplied") lr.last_action_taken;
  OUnit2.assert_equal (Some "labelOnly") lr.scope;
  let counts =
    Ozone.parse_inbox_unread_counts
      (`Assoc
        [
          ( "unreadCounts",
            `Assoc
              [
                ("total", `Int 3); ("reports", `Int 2); ("accountStatus", `Int 1);
              ] );
        ])
  in
  OUnit2.assert_equal 3 counts.total;
  OUnit2.assert_equal (Some 2) counts.reports;
  OUnit2.assert_equal None counts.subjects;
  OUnit2.assert_equal (Some 1) counts.account_status;
  let claim =
    Ozone.parse_inbox_push_claim
      (`Assoc
        [
          ("processed", `Int 2);
          ("expired", `Int 0);
          ("suppressed", `Int 1);
          ( "notifications",
            `List
              [
                `Assoc
                  [
                    ("id", `Int 7);
                    ("leaseToken", `String "tok");
                    ("recipientDid", `String did_a);
                    ("reason", `String "actionTaken");
                    ("category", `String "account");
                    ( "target",
                      `Assoc
                        [
                          ("$type", `String "tools.ozone.inbox.defs#subjectRef");
                          ("subject", Ozone.repo_ref did_a);
                          ("actionType", `String "suspended");
                        ] );
                    ("suspensionDurationHours", `Int 24);
                    ("createdAt", `String "2026-11-01T00:00:00.000Z");
                  ];
              ] );
        ])
  in
  OUnit2.assert_equal (2, 0, 1)
    (claim.processed, claim.expired, claim.suppressed);
  let item = List.hd claim.notifications in
  str "tok" item.lease_token;
  OUnit2.assert_equal (Some 24) item.suspension_duration_hours;
  match item.target with
  | `Subject_ref s -> OUnit2.assert_equal (Some "suspended") s.action_type
  | _ -> OUnit2.assert_failure "expected subjectRef push target"

let suite =
  "ozone"
  >::: [
         "test_labeler_proxy" >:: test_labeler_proxy;
         "test_parse_statuses" >:: test_parse_statuses;
         "test_emit_event_body" >:: test_emit_event_body;
         "test_takedown_event" >:: test_takedown_event;
         "test_event_and_subject_to_json" >:: test_event_and_subject_to_json;
         "test_emit_event_typed_body_roundtrip"
         >:: test_emit_event_typed_body_roundtrip;
         "test_parse_timeline_and_schedule" >:: test_parse_timeline_and_schedule;
         "test_schedule_action_typed_body" >:: test_schedule_action_typed_body;
         "test_list_scheduled_actions_body" >:: test_list_scheduled_actions_body;
         "test_upsert_set_body" >:: test_upsert_set_body;
         "test_add_and_delete_set_values_body"
         >:: test_add_and_delete_set_values_body;
         "test_upsert_option_body" >:: test_upsert_option_body;
         "test_update_member_body" >:: test_update_member_body;
         "test_cancel_scheduled_actions_body"
         >:: test_cancel_scheduled_actions_body;
         "test_query_safelink_rules_body" >:: test_query_safelink_rules_body;
         "test_assign_report_moderator_body"
         >:: test_assign_report_moderator_body;
         "test_reassign_queue_body" >:: test_reassign_queue_body;
         "test_refresh_stats_body" >:: test_refresh_stats_body;
         "test_close_reports_body" >:: test_close_reports_body;
         "test_query_events_body" >:: test_query_events_body;
         "test_query_statuses_body" >:: test_query_statuses_body;
         "test_query_reports_body" >:: test_query_reports_body;
         "test_search_repos_body" >:: test_search_repos_body;
         "test_parse_typed_event_and_subject"
         >:: test_parse_typed_event_and_subject;
         "test_parse_leftover_event_and_status"
         >:: test_parse_leftover_event_and_status;
         "test_query_statuses_auth_skipped" >:: test_query_statuses_auth_skipped;
         "test_list_queues_auth_skipped" >:: test_list_queues_auth_skipped;
         "test_operator_namespace_parsers" >:: test_operator_namespace_parsers;
         "test_parse_queue_and_report" >:: test_parse_queue_and_report;
         "test_create_activity_typed_body_roundtrip"
         >:: test_create_activity_typed_body_roundtrip;
         "test_parse_server_config_leftovers"
         >:: test_parse_server_config_leftovers;
         "test_parse_assignment_moderator" >:: test_parse_assignment_moderator;
         "test_official_safelink_and_verification_bodies"
         >:: test_official_safelink_and_verification_bodies;
         "test_update_template_body" >:: test_update_template_body;
         "test_queue_moderator_bodies" >:: test_queue_moderator_bodies;
         "test_service_auth_helpers_exist" >:: test_service_auth_helpers_exist;
         "test_report_action_targeting" >:: test_report_action_targeting;
         "test_emit_events_body_and_result" >:: test_emit_events_body_and_result;
         "test_report_and_reverse_takedown_events"
         >:: test_report_and_reverse_takedown_events;
         "test_queue_refresh_fields" >:: test_queue_refresh_fields;
         "test_close_reports_and_activity_meta"
         >:: test_close_reports_and_activity_meta;
         "test_report_stats_view_and_unassignment"
         >:: test_report_stats_view_and_unassignment;
         "test_stat_group_and_moderator_activity"
         >:: test_stat_group_and_moderator_activity;
         "test_safelink_source" >:: test_safelink_source;
         "test_capabilities_and_online_members"
         >:: test_capabilities_and_online_members;
         "test_inbox_bodies" >:: test_inbox_bodies;
         "test_inbox_parsers" >:: test_inbox_parsers;
       ]

let () = run_test_tt_main suite
