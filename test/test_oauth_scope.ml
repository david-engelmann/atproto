open OUnit2
open Atproto.Oauth_scope

let test_atproto_and_transition _ =
  let scopes = Oauth_scope.parse "atproto transition:generic" in
  OUnit2.assert_equal 2 (List.length scopes);
  Oauth_scope.require_atproto scopes;
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "atproto transition:generic"
    (Oauth_scope.serialize scopes)

let test_repo_and_rpc _ =
  let repo = Oauth_scope.parse_one "repo:app.bsky.feed.post" in
  OUnit2.assert_equal Oauth_scope.Repo repo.resource;
  OUnit2.assert_equal (Some "app.bsky.feed.post") repo.positional;
  let rpc =
    Oauth_scope.parse_one
      "rpc:com.atproto.moderation.createReport?aud=did:web:api.bsky.app%23bsky_appview"
  in
  OUnit2.assert_equal
    [ "com.atproto.moderation.createReport" ]
    (Oauth_scope.lxm_of rpc);
  OUnit2.assert_equal
    [ "did:web:api.bsky.app#bsky_appview" ]
    (Oauth_scope.aud_of rpc)

let test_rpc_double_wildcard_rejected _ =
  OUnit2.assert_raises
    (Oauth_scope.Invalid "rpc scope cannot wildcard both lxm and aud")
    (fun () -> ignore (Oauth_scope.parse_one "rpc:*?aud=*"))

let test_repo_glob_rejected _ =
  OUnit2.assert_raises
    (Oauth_scope.Invalid "repo collection globs are not allowed") (fun () ->
      ignore (Oauth_scope.parse_one "repo:app.bsky.*"));
  OUnit2.assert_raises
    (Oauth_scope.Invalid "repo collection must be an NSID or *: not-a-nsid")
    (fun () -> ignore (Oauth_scope.parse_one "repo:not-a-nsid"))

let test_blob_and_include _ =
  let blob = Oauth_scope.parse_one "blob:*/*" in
  OUnit2.assert_equal Oauth_scope.Blob blob.resource;
  let inc =
    Oauth_scope.parse_one
      "include:app.bsky.authBasicFeatures?aud=did:web:api.bsky.app%23bsky_appview"
  in
  OUnit2.assert_equal Oauth_scope.Include inc.resource;
  OUnit2.assert_equal (Some "app.bsky.authBasicFeatures") inc.positional;
  OUnit2.assert_equal
    ("app.bsky.authBasicFeatures", Some "did:web:api.bsky.app#bsky_appview")
    (Oauth_scope.include_of inc);
  OUnit2.assert_equal
    ("com.example.baz", Some "did:web:example.com#my_service")
    (Oauth_scope.include_of
       (Oauth_scope.parse_one
          "include?aud=did:web:example.com%23my_service&nsid=com.example.baz"));
  (* include-scope.test.ts: invalid include tokens. *)
  List.iter
    (fun bad ->
      OUnit2.assert_bool bad
        (match Oauth_scope.parse_one bad with
        | _ -> false
        | exception Oauth_scope.Invalid _ -> true))
    [
      "include";
      "include:";
      "include:com..example";
      "include:com";
      "include:nsid";
      "include:com.example.baz?aud=";
      "include:com.example.baz?aud=*";
      "include:com.example.baz?aud=did:web:example.com";
      "include:com.example.baz?aud=invalid^did";
      "include:com.example.baz?other=1";
      "include:com.example.baz?nsid=com.example.bar";
      "rpc:com.example.foo?aud=did:web:example.com";
      "rpc:com.example.foo?aud=did:key:zQ3sh%23x";
      "rpc:com.example.foo?aud=*&aud=did:web:example.com%23svc";
    ];
  ignore
    (Oauth_scope.parse_one
       "rpc:com.example.foo?aud=did:web:localhost%253A2584%23svc");
  ignore
    (Oauth_scope.parse_one
       "rpc:com.example.foo?aud=did:plc:ewvi7nxzyoun6zhxrhs64oiz%23atproto_labeler")

let test_account_identity _ =
  let acc = Oauth_scope.parse_one "account:email?action=read" in
  OUnit2.assert_equal Oauth_scope.Account acc.resource;
  let id_ = Oauth_scope.parse_one "identity:handle" in
  OUnit2.assert_equal Oauth_scope.Identity id_.resource

let test_subset_and_require _ =
  OUnit2.assert_bool "subset"
    (Oauth_scope.is_subset ~requested:"atproto repo:app.bsky.feed.post"
       ~declared:"atproto repo:app.bsky.feed.post transition:generic");
  OUnit2.assert_bool "not subset"
    (not
       (Oauth_scope.is_subset ~requested:"atproto transition:generic"
          ~declared:"atproto"));
  OUnit2.assert_raises (Oauth_scope.Invalid "scope list must include atproto")
    (fun () -> ignore (Oauth_scope.parse_and_require "repo:app.bsky.feed.post"))

let test_metadata_parses_granular _ =
  let meta =
    Atproto.Oauth.Oauth.public_metadata
      ~client_id:"https://client.example/client-metadata.json"
      ~redirect_uris:[ "https://client.example/cb" ]
      ~scope:
        "atproto repo:app.bsky.actor.profile \
         rpc:app.bsky.feed.getTimeline?aud=*"
      ()
  in
  Atproto.Oauth.Oauth.validate_metadata meta

let appview = "did:web:api.bsky.app#bsky_appview"

let test_official_permission_sets _ =
  List.iter
    (fun nsid ->
      OUnit2.assert_bool nsid (Oauth_scope.is_official_include nsid);
      ignore (Oauth_scope.parse_one ("include:" ^ nsid)))
    Oauth_scope.official_include_nsids;
  OUnit2.assert_bool "unknown include"
    (not (Oauth_scope.is_official_include "app.bsky.authBasicFeatures"));
  (match
     Oauth_scope.expand_include_nsid ~aud:appview "app.bsky.authCreatePosts"
   with
  | None -> OUnit2.assert_failure "expected bundled authCreatePosts"
  | Some scopes ->
      OUnit2.assert_bool "expands repo:post"
        (List.exists
           (fun s ->
             s.Oauth_scope.resource = Oauth_scope.Repo
             && s.Oauth_scope.positional = Some "app.bsky.feed.post")
           scopes);
      OUnit2.assert_bool "expands video rpc"
        (List.exists
           (fun s ->
             s.Oauth_scope.resource = Oauth_scope.Rpc
             && s.Oauth_scope.positional = Some "app.bsky.video.uploadVideo")
           scopes));
  (match
     Oauth_scope.expand_include_nsid ~aud:appview "app.bsky.authFullApp"
   with
  | None -> OUnit2.assert_failure "expected bundled authFullApp"
  | Some scopes ->
      OUnit2.assert_bool "expands repo:referencelistoptout"
        (List.exists
           (fun s ->
             s.Oauth_scope.resource = Oauth_scope.Repo
             && s.Oauth_scope.positional
                = Some "app.bsky.graph.referencelistoptout")
           scopes);
      OUnit2.assert_bool "expands bookmark rpc"
        (List.exists
           (fun s ->
             s.Oauth_scope.resource = Oauth_scope.Rpc
             && s.Oauth_scope.positional
                = Some "app.bsky.bookmark.createBookmark")
           scopes));
  (match
     Oauth_scope.expand_include_nsid ~aud:appview "app.bsky.authViewAll"
   with
  | None -> OUnit2.assert_failure "expected bundled authViewAll"
  | Some scopes ->
      OUnit2.assert_bool "authViewAll is rpc-only"
        (scopes <> []
        && List.for_all
             (fun s ->
               s.Oauth_scope.resource = Oauth_scope.Rpc
               && Oauth_scope.aud_of s = [ appview ])
             scopes));
  (* Without the include's aud, inheritAud rpc permissions are dropped
     (upstream IncludeScope); repo permissions stay. *)
  (match Oauth_scope.expand_include_nsid "app.bsky.authCreatePosts" with
  | None -> OUnit2.assert_failure "expected bundled authCreatePosts"
  | Some scopes ->
      OUnit2.assert_bool "no rpc without aud"
        (scopes <> []
        && List.for_all
             (fun s -> s.Oauth_scope.resource = Oauth_scope.Repo)
             scopes));
  match Oauth_scope.expand_include_nsid "app.bsky.authDeleteContent" with
  | None -> OUnit2.assert_failure "expected bundled authDeleteContent"
  | Some scopes ->
      OUnit2.assert_bool "authDeleteContent deletes posts"
        (List.exists
           (fun s ->
             s.Oauth_scope.resource = Oauth_scope.Repo
             && s.Oauth_scope.positional = Some "app.bsky.feed.post"
             && List.mem ("action", "delete") s.Oauth_scope.params)
           scopes)

let test_chat_scopes _ =
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "atproto transition:generic transition:chat.bsky"
    Oauth_scope.default_chat_scope;
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    "atproto include:chat.bsky.authFullChatClient"
    Oauth_scope.full_chat_client_scope;
  ignore (Oauth_scope.parse_and_require Oauth_scope.default_chat_scope);
  ignore (Oauth_scope.parse_and_require Oauth_scope.full_chat_client_scope);
  OUnit2.assert_equal
    ~printer:(fun x -> x)
    Oauth_scope.default_chat_scope Atproto.Oauth.Oauth.default_chat_scope;
  OUnit2.assert_bool "transition chat"
    (Oauth_scope.has_chat Oauth_scope.transition_chat);
  OUnit2.assert_bool "include full chat"
    (Oauth_scope.has_chat Oauth_scope.include_full_chat_client);
  OUnit2.assert_bool "default chat scope"
    (Oauth_scope.has_chat Oauth_scope.default_chat_scope);
  OUnit2.assert_bool "generic is not chat"
    (not (Oauth_scope.has_chat "atproto transition:generic"));
  match
    Oauth_scope.expand_include_nsid ~aud:"did:web:api.bsky.chat#bsky_chat"
      Oauth_scope.full_chat_client_nsid
  with
  | None -> OUnit2.assert_failure "expected bundled authFullChatClient"
  | Some scopes ->
      OUnit2.assert_bool "expands listConvos"
        (List.exists
           (fun s ->
             s.Oauth_scope.resource = Oauth_scope.Rpc
             && s.Oauth_scope.positional = Some "chat.bsky.convo.listConvos")
           scopes);
      OUnit2.assert_bool "expands sendMessage"
        (List.exists
           (fun s ->
             s.Oauth_scope.resource = Oauth_scope.Rpc
             && s.Oauth_scope.positional = Some "chat.bsky.convo.sendMessage")
           scopes)

(* [space:] permissions: vectors from bluesky-social/atproto#6031
   packages/oauth/oauth-scopes/src/scopes/space-permission.test.ts *)
module S = Oauth_scope.Space

let pp x = x

let forum =
  S.target ~space_type:"com.atmoboards.forum" ~authority:"did:plc:abc"
    ~skey:"default"

let wildcard = S.target ~space_type:"*" ~authority:"*" ~skey:"*"
let thread = "com.atmoboards.thread"

let grant ?(params = "") () =
  S.of_string ("space:com.atmoboards.forum?authority=*" ^ params)

let test_space_parse _ =
  let p = S.of_string "space:com.atmoboards.forum" in
  assert_equal ~printer:pp "com.atmoboards.forum" p.space_type;
  assert_equal ~printer:pp "self" p.authority;
  assert_equal ~printer:pp "*" p.skey;
  assert_equal None p.collection;
  assert_equal [ "read"; "create"; "update"; "delete" ] p.action;
  assert_equal None p.manage;
  let p =
    S.of_string
      "space:com.atmoboards.forum?authority=did:plc:abc&skey=default&collection=com.atmoboards.thread&action=create&action=update&manage=update&manage=delete"
  in
  assert_equal ~printer:pp "did:plc:abc" p.authority;
  assert_equal ~printer:pp "default" p.skey;
  assert_equal (Some [ thread ]) p.collection;
  assert_equal [ "create"; "update" ] p.action;
  assert_equal (Some [ "update"; "delete" ]) p.manage;
  List.iter
    (fun bad -> assert_equal ~msg:bad None (S.of_string_opt bad))
    [
      "repo:com.atmoboards.forum";
      "space";
      "space:invalid";
      "space?type=com.atmoboards.forum";
      "space:*?authority=not-a-did";
      "space:com.atmoboards.forum?action=bogus";
      "space:com.atmoboards.forum?manage=bogus";
      "space:com.atmoboards.forum?collection=not_an_nsid";
      "space:com.atmoboards.forum?skey=";
      "space:com.atmoboards.forum?skey=..";
      "space:com.atmoboards.forum?skey=a%2Fb";
    ];
  (* the generic parser validates space tokens too *)
  assert_raises (Oauth_scope.Invalid "invalid space scope action: bogus")
    (fun () ->
      Oauth_scope.parse "atproto space:com.atmoboards.forum?action=bogus");
  assert_equal 2
    (List.length (Oauth_scope.parse "atproto space:com.atmoboards.forum"))

let test_space_consistency _ =
  List.iter
    (fun (input, expected) ->
      assert_equal ~msg:input ~printer:pp expected
        (S.to_string (S.of_string input)))
    [
      ("space:com.atmoboards.forum", "space:com.atmoboards.forum");
      ("space?spaceType=com.atmoboards.forum", "space:com.atmoboards.forum");
      ( "space:com.atmoboards.forum?authority=self&skey=*",
        "space:com.atmoboards.forum" );
      ( "space:com.atmoboards.forum?action=delete&action=update&action=create&action=read",
        "space:com.atmoboards.forum" );
      ( "space:com.atmoboards.forum?action=delete&action=read_self",
        "space:com.atmoboards.forum?action=read_self&action=delete" );
      ( "space:com.atmoboards.forum?manage=delete&manage=update",
        "space:com.atmoboards.forum?manage=update&manage=delete" );
      ( "space:com.atmoboards.forum?collection=com.atmoboards.thread&collection=com.atmoboards.reply&collection=com.atmoboards.thread",
        "space:com.atmoboards.forum?collection=com.atmoboards.reply&collection=com.atmoboards.thread"
      );
      ( "space:com.atmoboards.forum?collection=com.atmoboards.thread&collection=*",
        "space:com.atmoboards.forum?collection=*" );
      ("space:*?authority=*", "space:*?authority=*");
      ( "space?action=create&collection=com.atmoboards.thread&skey=default&authority=did:plc:abc&spaceType=com.atmoboards.forum",
        "space:com.atmoboards.forum?authority=did:plc:abc&skey=default&collection=com.atmoboards.thread&action=create"
      );
      ( "space:com.atmoboards.forum?action=read&manage=update",
        "space:com.atmoboards.forum?action=read&manage=update" );
    ]

let test_space_scope_needed_for _ =
  assert_equal ~printer:pp
    "space:com.atmoboards.forum?authority=did:plc:abc&skey=default&action=read"
    (S.scope_needed_for forum S.Read);
  assert_equal ~printer:pp
    "space:com.atmoboards.forum?authority=did:plc:abc&skey=default&collection=com.atmoboards.thread&action=create"
    (S.scope_needed_for forum (S.Write ("create", thread)));
  assert_equal ~printer:pp
    "space:com.atmoboards.forum?authority=did:plc:abc&skey=default&action=read_self&manage=update"
    (S.scope_needed_for forum (S.Manage "update"));
  assert_equal ~printer:pp "space:*?authority=*&action=read_self"
    (S.scope_needed_for wildcard S.Read_self);
  List.iter
    (fun op ->
      assert_bool "suggested scope matches"
        (S.matches (S.of_string (S.scope_needed_for forum op)) forum op))
    [
      S.Read;
      S.Read_self;
      S.Write ("create", thread);
      S.Write ("delete", "*");
      S.Manage "delete";
    ]

let test_space_matches _ =
  assert_bool "read" (S.matches (grant ()) forum S.Read);
  assert_bool "action excludes read"
    (not (S.matches (grant ~params:"&action=create" ()) forum S.Read));
  assert_bool "read-only grant"
    (not
       (S.matches
          (grant ~params:"&action=read&collection=*" ())
          forum
          (S.Write ("create", thread))));
  assert_bool "no collection, no writes"
    (not (S.matches (grant ()) forum (S.Write ("create", thread))));
  assert_bool "collection=*"
    (S.matches
       (grant ~params:"&collection=*" ())
       forum
       (S.Write ("create", thread)));
  assert_bool "every collection needs *"
    (S.matches
       (grant ~params:"&collection=*" ())
       forum
       (S.Write ("delete", "*")));
  assert_bool "named collection is not *"
    (not
       (S.matches
          (grant ~params:("&collection=" ^ thread) ())
          forum
          (S.Write ("delete", "*"))));
  let named = grant ~params:("&collection=" ^ thread) () in
  assert_bool "named collection"
    (S.matches named forum (S.Write ("create", thread)));
  assert_bool "other collection"
    (not (S.matches named forum (S.Write ("create", "com.atmoboards.reply"))));
  let manage = grant ~params:"&manage=update" () in
  assert_bool "manage update" (S.matches manage forum (S.Manage "update"));
  assert_bool "manage delete" (not (S.matches manage forum (S.Manage "delete")));
  assert_bool "no manage by default"
    (not (S.matches (grant ()) forum (S.Manage "update")));
  assert_bool "read implies read_self"
    (S.matches (grant ~params:"&action=read" ()) forum S.Read_self);
  let self_only = grant ~params:"&action=read_self" () in
  assert_bool "read_self" (S.matches self_only forum S.Read_self);
  assert_bool "read_self is not read" (not (S.matches self_only forum S.Read));
  assert_bool "read_self ignores collection"
    (S.matches
       (grant ~params:("&action=read_self&collection=" ^ thread) ())
       forum S.Read_self);
  let any = S.of_string "space:*?authority=*" in
  assert_bool "any type"
    (S.matches any
       (S.target ~space_type:"com.example.group" ~authority:"did:plc:abc"
          ~skey:"default")
       S.Read);
  assert_bool "other type"
    (not
       (S.matches (grant ())
          (S.target ~space_type:"com.example.group" ~authority:"did:plc:abc"
             ~skey:"default")
          S.Read));
  let exact =
    S.of_string "space:com.atmoboards.forum?authority=did:plc:abc&skey=default"
  in
  assert_bool "exact" (S.matches exact forum S.Read);
  assert_bool "other authority"
    (not
       (S.matches exact
          (S.target ~space_type:"com.atmoboards.forum"
             ~authority:"did:plc:other" ~skey:"default")
          S.Read));
  assert_bool "other skey"
    (not
       (S.matches exact
          (S.target ~space_type:"com.atmoboards.forum" ~authority:"did:plc:abc"
             ~skey:"other")
          S.Read));
  assert_bool "wildcard target, narrow grant"
    (not (S.matches (grant ()) wildcard S.Read_self));
  assert_bool "wildcard target, wildcard grant"
    (S.matches any wildcard S.Read_self);
  assert_bool "unresolved self"
    (not (S.matches (S.of_string "space:com.atmoboards.forum") forum S.Read));
  (* a space ref as the target; its DID is the authority *)
  let tg =
    S.target_of_ref "at:space/did:plc:abc/com.atmoboards.forum/default"
  in
  assert_bool "space ref"
    (S.allows "atproto space:com.atmoboards.forum?authority=did:plc:abc" tg
       S.Read);
  assert_bool "space ref, other scope"
    (not (S.allows "atproto transition:generic" tg S.Read))

let test_space_issuance _ =
  let p =
    S.resolve_authority
      (S.of_string "space:com.atmoboards.forum?action=read")
      ~did:"did:plc:abc"
  in
  assert_equal ~printer:pp
    "space:com.atmoboards.forum?authority=did:plc:abc&action=read"
    (S.to_string p);
  assert_bool "resolved matches" (S.matches p forum S.Read);
  let g = grant () in
  assert_bool "non-self unchanged"
    (S.resolve_authority g ~did:"did:plc:abc" == g);
  let d = S.with_default_collections g [ thread; "com.atmoboards.reply" ] in
  assert_equal ~printer:pp
    "space:com.atmoboards.forum?authority=*&collection=com.atmoboards.reply&collection=com.atmoboards.thread"
    (S.to_string d);
  assert_bool "defaulted collection"
    (S.matches d forum (S.Write ("create", thread)));
  let named = grant ~params:("&collection=" ^ thread) () in
  assert_bool "named unchanged"
    (S.with_default_collections named [ "com.atmoboards.reply" ] == named);
  assert_bool "empty list no-op" (S.with_default_collections g [] == g);
  assert_equal ~printer:pp
    "space:com.atmoboards.forum?authority=did:plc:abc&skey=default&collection=com.atmoboards.thread&action=create"
    (S.to_string
       {
         S.space_type = "com.atmoboards.forum";
         authority = "did:plc:abc";
         skey = "default";
         collection = Some [ thread ];
         action = [ "create" ];
         manage = None;
       })

(* include-scope.test.ts: space permissions of a permission set, under
   its authority only. *)
let calendar_set =
  Atproto.Lexicon.Lexicon.parse_permission_set
    (Yojson.Safe.from_string
       {|{"lexicon":1,"id":"com.example.calendar.auth","defs":{"main":{"type":"permission-set","permissions":[
         {"type":"permission","resource":"space","spaceType":"com.example.calendar.group","action":["read","create","update","delete"]},
         {"type":"permission","resource":"space","spaceType":"com.example.calendar.event","authority":"*","collection":["com.other.note"]},
         {"type":"permission","resource":"space","spaceType":"com.other.group"},
         {"type":"permission","resource":"space","spaceType":"*","authority":"*"},
         {"type":"permission","resource":"space","spaceType":["com.example.calendar.group"]},
         {"type":"permission","resource":"space","spaceType":"com.example.calendar.group","collection":"com.example.calendar.event"},
         {"type":"permission","resource":"space","spaceType":"com.example.calendar.group","bogus":true}
       ]}}}|})

(* include-scope.test.ts [buildPermissions]: what an include of
   com.example.calendar.auth grants, per permission. *)
let expand ?aud perms =
  Atproto.Lexicon.Lexicon.parse_permission_set
    (Yojson.Safe.from_string
       (Printf.sprintf
          {|{"lexicon":1,"id":"com.example.calendar.auth","defs":{"main":{"type":"permission-set","permissions":[%s]}}}|}
          (String.concat "," perms)))
  |> Oauth_scope.expand_include ?aud
  |> List.map Oauth_scope.to_string

let test_include_expansion_vectors _ =
  let eq ?aud expected perms =
    assert_equal ~printer:(String.concat " ") expected (expand ?aud perms)
  in
  let foo = "did:web:example.com#foo" in
  (* blob, account, identity: never through a permission set *)
  eq [] [ {|{"type":"permission","resource":"blob","accept":["image/*"]}|} ];
  eq []
    [
      {|{"type":"permission","resource":"account","attr":"email","action":["read"]}|};
    ];
  eq [] [ {|{"type":"permission","resource":"identity","attr":"handle"}|} ];
  (* rpc *)
  eq
    [ "rpc:com.example.calendar.listEvents?aud=*" ]
    [
      {|{"type":"permission","resource":"rpc","aud":"*","lxm":["com.example.calendar.listEvents"]}|};
    ];
  eq ~aud:foo
    [
      "rpc:com.example.calendar.listEvents?aud=did:web:example.com%23foo";
      "rpc:com.example.calendar.getEventDetails?aud=did:web:example.com%23foo";
    ]
    [
      {|{"type":"permission","resource":"rpc","inheritAud":true,"lxm":["com.example.calendar.listEvents"]}|};
      {|{"type":"permission","resource":"rpc","inheritAud":true,"lxm":["com.example.calendar.getEventDetails"]}|};
    ];
  List.iter
    (fun p -> eq ~aud:"did:web:example.com#bar" [] [ p ])
    [
      {|{"type":"permission","resource":"rpc","aud":"did:web:example.com#foo","lxm":["com.example.calendar.listEvents"]}|};
      {|{"type":"permission","resource":"rpc","aud":"*","lxm":"com.example.calendar.listEvents"}|};
      {|{"type":"permission","resource":"rpc","aud":"*","lxm":["com.example.calendar.listEvents"],"extra":"property"}|};
      {|{"type":"permission","resource":"rpc","aud":"*"}|};
      {|{"type":"permission","resource":"rpc","lxm":["com.example.calendar.listEvents"]}|};
      {|{"type":"permission","resource":"rpc"}|};
      {|{"type":"permission","resource":"rpc","aud":"did:web:example.com#foo","inheritAud":true,"lxm":["com.example.calendar.listEvents"]}|};
      {|{"type":"permission","resource":"rpc","aud":"*","lxm":["com.atproto.moderation.createReport"]}|};
      {|{"type":"permission","resource":"rpc","aud":"*","lxm":["*"]}|};
      {|{"type":"permission","resource":"rpc","aud":"*","inheritAud":false,"lxm":["com.example.calendar.listEvents"]}|};
    ];
  eq []
    [
      {|{"type":"permission","resource":"rpc","inheritAud":true,"lxm":["com.example.calendar.listEvents"]}|};
    ];
  (* repo *)
  eq
    [ "repo:com.example.calendar.event" ]
    [
      {|{"type":"permission","resource":"repo","collection":["com.example.calendar.event"],"action":["create","update","delete"]}|};
    ];
  eq
    [
      "repo:com.example.calendar.event?action=update&action=delete";
      "repo:com.example.calendar.event?action=create&action=delete";
      "repo:com.example.calendar.rsvp?action=create&action=delete";
    ]
    [
      {|{"type":"permission","resource":"repo","collection":["com.example.calendar.event"],"action":["delete","update"]}|};
      {|{"type":"permission","resource":"repo","collection":["com.example.calendar.rsvp","com.example.calendar.event"],"action":["delete","create"]}|};
    ];
  List.iter
    (fun p -> eq [] [ p ])
    [
      {|{"type":"permission","resource":"repo","collection":"com.example.calendar.event","action":["create"]}|};
      {|{"type":"permission","resource":"repo","collection":["com.example.calendar.event"],"action":"all"}|};
      {|{"type":"permission","resource":"repo","collection":["com.example.calendar.event"],"action":["create","update","manage"]}|};
      {|{"type":"permission","resource":"repo","collection":["app.bsky.feed.post"],"action":["create"]}|};
      {|{"type":"permission","resource":"repo","collection":["com.example.calendar.event","app.bsky.feed.post"]}|};
      {|{"type":"permission","resource":"repo","collection":["*"]}|};
      {|{"type":"permission","resource":"repo","action":["create"]}|};
      {|{"type":"permission","resource":"repo","collection":["com.example.calendar.event"],"extra":1}|};
    ]

let test_space_include _ =
  assert_equal ~printer:(String.concat " ")
    [
      "space:com.example.calendar.group";
      "space:com.example.calendar.event?authority=*&collection=com.other.note";
    ]
    (List.map S.to_string (S.of_permission_set calendar_set));
  assert_equal ~printer:(String.concat " ")
    [
      "space:com.example.calendar.group";
      "space:com.example.calendar.event?authority=*&collection=com.other.note";
    ]
    (List.map Oauth_scope.to_string (Oauth_scope.expand_include calendar_set));
  let get_permission_set = function
    | "com.example.calendar.auth" -> Some calendar_set
    | _ -> None
  in
  assert_equal ~printer:(String.concat " ")
    [
      "space:com.example.calendar.group";
      "space:com.example.calendar.event?authority=*&collection=com.other.note";
      "space:com.atmoboards.forum";
    ]
    (List.map S.to_string
       (S.of_scopes ~get_permission_set
          "atproto include:com.example.calendar.auth include:com.unknown.auth \
           space:com.atmoboards.forum"));
  assert_equal [] (S.of_scopes "include:com.example.calendar.auth");
  assert_bool "parent authority"
    (S.is_parent_authority ~include_nsid:"com.example.calendar.auth"
       "com.example.calendar.group");
  assert_bool "sibling authority"
    (not
       (S.is_parent_authority ~include_nsid:"com.example.calendar.auth"
          "com.example.calendars.group"))

let test_space_wire_edges _ =
  (* upstream leaves "%" unescaped (normalizeURIComponent) *)
  assert_equal ~printer:pp
    "space:com.example.y?authority=did:web:localhost%3A1234"
    (S.to_string
       {
         S.space_type = "com.example.y";
         authority = "did:web:localhost%3A1234";
         skey = "*";
         collection = None;
         action = [ "read"; "create"; "update"; "delete" ];
         manage = None;
       });
  (* an empty positional plus a named spaceType is rejected, as upstream *)
  List.iter
    (fun bad ->
      match Oauth_scope.parse bad with
      | _ -> assert_failure ("accepted " ^ bad)
      | exception Oauth_scope.Invalid _ -> ())
    [ "space:?spaceType=com.atmoboards.forum"; "space:" ]

let suite =
  "oauth_scope"
  >::: [
         "test_atproto_and_transition" >:: test_atproto_and_transition;
         "test_repo_and_rpc" >:: test_repo_and_rpc;
         "test_rpc_double_wildcard_rejected"
         >:: test_rpc_double_wildcard_rejected;
         "test_repo_glob_rejected" >:: test_repo_glob_rejected;
         "test_blob_and_include" >:: test_blob_and_include;
         "test_account_identity" >:: test_account_identity;
         "test_subset_and_require" >:: test_subset_and_require;
         "test_metadata_parses_granular" >:: test_metadata_parses_granular;
         "test_official_permission_sets" >:: test_official_permission_sets;
         "test_chat_scopes" >:: test_chat_scopes;
         "test_space_parse" >:: test_space_parse;
         "test_space_consistency" >:: test_space_consistency;
         "test_space_scope_needed_for" >:: test_space_scope_needed_for;
         "test_space_matches" >:: test_space_matches;
         "test_space_issuance" >:: test_space_issuance;
         "test_space_include" >:: test_space_include;
         "test_include_expansion_vectors" >:: test_include_expansion_vectors;
         "test_space_wire_edges" >:: test_space_wire_edges;
       ]

let () = run_test_tt_main suite
