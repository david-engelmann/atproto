open Session
open Actor
open Xrpc

(** [app.bsky.notification] — list, prefs, activity subscriptions, and
    push.

    List / prefs / activity subscriptions are AppView session XRPC.
    [registerPush] / [unregisterPush] are clients for a hosted push
    service: the caller supplies [serviceDid] plus a device token.
    Official Bluesky push is closed to the official app. Third-party
    clients host their own gateway. This library does not send APNs /
    FCM and does not invent a [serviceDid] or token.

    Optional [atproto-proxy] ([effective_push_proxy]: explicit [proxy],
    else [ATP_PUSH_DID]) is needed when the PDS does not route
    [unregisterPush] to [\#bsky_notif] itself. [Xrpc.notif_proxy] is
    the public official fragment, not a default credential.

    Live register/unregister hops stay skippable unless [ATP_PUSH] is
    set. *)
module Notification = struct
  let env_truthy name =
    match Sys.getenv_opt name with
    | Some v ->
        let v = String.lowercase_ascii (String.trim v) in
        List.mem v [ "1"; "true"; "yes"; "on" ]
    | None -> false

  (** True when live hosted-push hops may run ([ATP_PUSH] is truthy).
      Default off so CI never registers a device token. *)
  let push_live_enabled : bool = env_truthy "ATP_PUSH"

  (** Lexicon [platform] knownValues. *)
  let platform_ios = "ios"

  let platform_android = "android"
  let platform_web = "web"

  let proxy_of_push_did_string (d : string) : Xrpc.proxy option =
    let d = String.trim d in
    if d = "" then None
    else if String.contains d '#' then Some (Xrpc.parse_proxy d)
    else Some { did = d; service = "bsky_notif" }

  let push_did_from_env () : Xrpc.proxy option =
    match Sys.getenv_opt "ATP_PUSH_DID" with
    | Some d -> proxy_of_push_did_string d
    | None -> None

  (** [atproto-proxy] for push XRPC: explicit [proxy], else
      [ATP_PUSH_DID]. No invented official default — third-party
      clients must supply their gateway DID. *)
  let effective_push_proxy ?proxy () : Xrpc.proxy option =
    match proxy with Some p -> Some p | None -> push_did_from_env ()

  let push_proxy_headers ?proxy () =
    match effective_push_proxy ?proxy () with
    | Some p -> [ Xrpc.proxy_header p ]
    | None -> []

  type strong_ref = { uri : string; cid : string }

  type like_record = {
    record_type : string;
    subject : strong_ref;
    created_at : string;
  }

  type follow_record = {
    record_type : string;
    subject : string;
    created_at : string;
  }

  type repost_record = {
    record_type : string;
    subject : strong_ref;
    created_at : string;
  }

  type reply = { root : strong_ref; parent : strong_ref }

  type reply_record = {
    text : string;
    record_type : string;
    langs : string list;
    reply : reply;
    created_at : string;
  }

  type unread_count = { count : int }
  type other_record = { reason : string; raw : Yojson.Safe.t }

  type quote_record = {
    text : string;
    record_type : string;
    langs : string list;
    embed : Embed.Embed.embed option;
    created_at : string;
  }

  type mention_record = {
    text : string;
    record_type : string;
    langs : string list;
    created_at : string;
  }

  type starterpack_record = {
    record_type : string;
    created_at : string option;
    raw : Yojson.Safe.t;
  }

  type verification_record = {
    record_type : string;
    created_at : string option;
    raw : Yojson.Safe.t;
  }

  type record =
    [ `Like of like_record
    | `Follow of follow_record
    | `Repost of repost_record
    | `Reply of reply_record
    | `Quote of quote_record
    | `Mention of mention_record
    | `Starterpack_joined of starterpack_record
    | `Verified of verification_record
    | `Unverified of verification_record
    | `Like_via_repost of like_record
    | `Repost_via_repost of repost_record
    | `Subscribed_post of mention_record
    | `Contact_match of other_record
    | `Other of other_record ]

  type notification = {
    uri : string;
    cid : string;
    author : Actor.short_profile;
    reason : string;
    reason_subject : string option;
    record : record;
    is_read : bool;
    indexed_at : string;
    labels : string list option;
    starter_pack : Yojson.Safe.t option;
  }

  type notification_page = {
    cursor : string option;
    notifications : notification list;
    priority : bool option;
    seen_at : string option;
  }

  type chat_preference = { include_ : string; push : bool }
  type filterable_preference = { include_ : string; list : bool; push : bool }
  type preference = { list : bool; push : bool }

  type preferences = {
    chat : chat_preference;
    follow : filterable_preference;
    like : filterable_preference;
    like_via_repost : filterable_preference;
    mention : filterable_preference;
    quote : filterable_preference;
    reply : filterable_preference;
    repost : filterable_preference;
    repost_via_repost : filterable_preference;
    starterpack_joined : preference;
    subscribed_post : preference;
    unverified : preference;
    verified : preference;
    original : Yojson.Safe.t;
  }

  type activity_subscription = { post : bool; reply : bool }

  type activity_subscription_page = {
    cursor : string option;
    subscriptions : Actor.short_profile list;
  }

  (*
  let lookup_record (r : string) : record =
    match r with
    | "like" -> Like
    | "follow" -> Follow
    | "repost" -> Repost
    | "reply" -> Reply

  let lookup_record_type (r : record) =
    match r with
    | Like -> like_record
    | Follow -> follow_record
    | Repost -> repost_record
    | Reply -> reply_record
    | Unknown -> like_record
  *)
  let parse_unread_count json : unread_count =
    let open Yojson.Safe.Util in
    let count = json |> member "count" |> to_int in
    { count }

  let parse_strong_ref json : strong_ref =
    let open Yojson.Safe.Util in
    let uri = json |> member "uri" |> to_string in
    let cid = json |> member "cid" |> to_string in
    { uri; cid }

  let parse_reply json : reply =
    let open Yojson.Safe.Util in
    let root = json |> member "root" |> parse_strong_ref in
    let parent = json |> member "parent" |> parse_strong_ref in
    { root; parent }

  let parse_reply_option json : reply option =
    let open Yojson.Safe.Util in
    try Some (json |> member "reply" |> parse_reply) with Type_error _ -> None

  let string_or_empty json field =
    match Yojson.Safe.Util.member field json with `String s -> s | _ -> ""

  let langs_of json =
    match Yojson.Safe.Util.member "langs" json with
    | `List items ->
        List.filter_map (function `String s -> Some s | _ -> None) items
    | _ -> []

  let parse_like_body json : like_record =
    let open Yojson.Safe.Util in
    {
      record_type = string_or_empty json "$type";
      subject = json |> member "subject" |> parse_strong_ref;
      created_at = string_or_empty json "createdAt";
    }

  let parse_repost_body json : repost_record =
    let open Yojson.Safe.Util in
    {
      record_type = string_or_empty json "$type";
      subject = json |> member "subject" |> parse_strong_ref;
      created_at = string_or_empty json "createdAt";
    }

  let parse_mention_body json : mention_record =
    {
      text = string_or_empty json "text";
      record_type = string_or_empty json "$type";
      langs = langs_of json;
      created_at = string_or_empty json "createdAt";
    }

  let parse_record json reason : record =
    let open Yojson.Safe.Util in
    match reason with
    | "like" -> `Like (parse_like_body json)
    | "like-via-repost" -> `Like_via_repost (parse_like_body json)
    | "follow" ->
        `Follow
          {
            record_type = string_or_empty json "$type";
            subject = string_or_empty json "subject";
            created_at = string_or_empty json "createdAt";
          }
    | "repost" -> `Repost (parse_repost_body json)
    | "repost-via-repost" -> `Repost_via_repost (parse_repost_body json)
    | "reply" ->
        let text = string_or_empty json "text" in
        let record_type = string_or_empty json "$type" in
        let langs = langs_of json in
        let reply =
          try json |> member "reply" |> parse_reply
          with Type_error _ ->
            { root = { uri = ""; cid = "" }; parent = { uri = ""; cid = "" } }
        in
        let created_at = string_or_empty json "createdAt" in
        `Reply { text; record_type; langs; reply; created_at }
    | "quote" ->
        `Quote
          {
            text = string_or_empty json "text";
            record_type = string_or_empty json "$type";
            langs = langs_of json;
            embed = Embed.Embed.parse_embed_option json;
            created_at = string_or_empty json "createdAt";
          }
    | "mention" -> `Mention (parse_mention_body json)
    | "subscribed-post" -> `Subscribed_post (parse_mention_body json)
    | "starterpack-joined" ->
        `Starterpack_joined
          {
            record_type = string_or_empty json "$type";
            created_at =
              (match json |> member "createdAt" with
              | `String s -> Some s
              | _ -> None);
            raw = json;
          }
    | "verified" ->
        `Verified
          {
            record_type = string_or_empty json "$type";
            created_at =
              (match json |> member "createdAt" with
              | `String s -> Some s
              | _ -> None);
            raw = json;
          }
    | "unverified" ->
        `Unverified
          {
            record_type = string_or_empty json "$type";
            created_at =
              (match json |> member "createdAt" with
              | `String s -> Some s
              | _ -> None);
            raw = json;
          }
    | "contact-match" -> `Contact_match { reason; raw = json }
    | _ -> `Other { reason; raw = json }

  let parse_notification json : notification =
    let open Yojson.Safe.Util in
    let uri = json |> member "uri" |> to_string in
    let cid = json |> member "cid" |> to_string in
    let author = json |> member "author" |> Actor.parse_short_profile in
    let reason = json |> member "reason" |> to_string in
    let reason_subject = Actor.extract_string_option json "reasonSubject" in
    let record_json = json |> member "record" in
    let record = parse_record record_json reason in
    let is_read = json |> member "isRead" |> to_bool in
    let indexed_at = json |> member "indexedAt" |> to_string in
    let labels = Label.Label.parse_label_values (json |> member "labels") in
    let starter_pack =
      match json |> member "starterPack" with
      | `Null -> None
      | other -> Some other
    in
    {
      uri;
      cid;
      author;
      reason;
      reason_subject;
      record;
      is_read;
      indexed_at;
      labels;
      starter_pack;
    }

  let parse_notification_page json : notification_page =
    let open Yojson.Safe.Util in
    {
      cursor =
        (match json |> member "cursor" with `String s -> Some s | _ -> None);
      notifications =
        (match json |> member "notifications" with
        | `List xs -> List.map parse_notification xs
        | _ -> []);
      priority =
        (match json |> member "priority" with `Bool b -> Some b | _ -> None);
      seen_at =
        (match json |> member "seenAt" with `String s -> Some s | _ -> None);
    }

  (** JSON body for [app.bsky.notification.updateSeen]. *)
  let update_seen_body ~seen_at : Yojson.Safe.t =
    `Assoc [ ("seenAt", `String seen_at) ]

  (** Unread count via [app.bsky.notification.getUnreadCount]. *)
  let get_unread_count (s : Session.session) : unread_count =
    Client.Client.get_json ~session:s "app.bsky.notification.getUnreadCount" []
    |> parse_unread_count

  (** Query-string pairs for [app.bsky.notification.listNotifications].
      Currently sent fields only: optional [reasons] / [priority] /
      [cursor] / [seenAt] / [limit]. *)
  let list_notifications_body ?(reasons = []) ?priority ?cursor ?seen_at ?limit
      () : (string * string) list =
    Client.Client.opt_int "limit" limit
    @ Client.Client.repeat_param "reasons" reasons
    @ Client.Client.opt_bool "priority" priority
    @ Client.Client.opt_pair "cursor" cursor
    @ Client.Client.opt_pair "seenAt" seen_at

  (** Notifications for the session via
      [app.bsky.notification.listNotifications]. Optional [reasons] /
      [priority] / [cursor] / [seen_at] map to the lexicon query. *)
  let list_notifications (s : Session.session) ?reasons ?priority ?cursor
      ?seen_at (limit : int) : notification list =
    Client.Client.get_json ~session:s "app.bsky.notification.listNotifications"
      (list_notifications_body ?reasons ?priority ?cursor ?seen_at ~limit ())
    |> parse_notification_page
    |> fun (p : notification_page) -> p.notifications

  (** Paginated notifications via
      [app.bsky.notification.listNotifications]. Optional [reasons] /
      [priority] / [cursor] / [seen_at] / [limit] map to the lexicon
      query. *)
  let list_notifications_page (s : Session.session) ?reasons ?priority ?cursor
      ?seen_at ?limit () : notification_page =
    Client.Client.get_json ~session:s "app.bsky.notification.listNotifications"
      (list_notifications_body ?reasons ?priority ?cursor ?seen_at ?limit ())
    |> parse_notification_page

  (** Mark notifications seen at [seen_at] via
      [app.bsky.notification.updateSeen]. Empty procedure output stays
      [""] for existing callers. *)
  let update_seen (s : Session.session) (seen_at : string) : string =
    let json =
      Client.Client.post_json ~session:s "app.bsky.notification.updateSeen"
        (Yojson.Safe.to_string (update_seen_body ~seen_at))
    in
    match json with `Assoc [] -> "" | j -> Yojson.Safe.to_string j

  let parse_chat_preference json : chat_preference =
    {
      include_ =
        (match Yojson.Safe.Util.member "include" json with
        | `String s -> s
        | _ -> "all");
      push =
        (match Yojson.Safe.Util.member "push" json with
        | `Bool b -> b
        | _ -> false);
    }

  let parse_filterable_preference json : filterable_preference =
    {
      include_ =
        (match Yojson.Safe.Util.member "include" json with
        | `String s -> s
        | _ -> "all");
      list =
        (match Yojson.Safe.Util.member "list" json with
        | `Bool b -> b
        | _ -> false);
      push =
        (match Yojson.Safe.Util.member "push" json with
        | `Bool b -> b
        | _ -> false);
    }

  let parse_preference json : preference =
    {
      list =
        (match Yojson.Safe.Util.member "list" json with
        | `Bool b -> b
        | _ -> false);
      push =
        (match Yojson.Safe.Util.member "push" json with
        | `Bool b -> b
        | _ -> false);
    }

  let empty_filterable : filterable_preference =
    { include_ = "all"; list = false; push = false }

  let empty_preference : preference = { list = false; push = false }

  let parse_preferences json : preferences =
    let open Yojson.Safe.Util in
    let prefs =
      match json |> member "preferences" with `Assoc _ as p -> p | _ -> json
    in
    {
      chat =
        (match prefs |> member "chat" with
        | `Assoc _ as c -> parse_chat_preference c
        | _ -> { include_ = "all"; push = false });
      follow =
        (match prefs |> member "follow" with
        | `Assoc _ as c -> parse_filterable_preference c
        | _ -> empty_filterable);
      like =
        (match prefs |> member "like" with
        | `Assoc _ as c -> parse_filterable_preference c
        | _ -> empty_filterable);
      like_via_repost =
        (match prefs |> member "likeViaRepost" with
        | `Assoc _ as c -> parse_filterable_preference c
        | _ -> empty_filterable);
      mention =
        (match prefs |> member "mention" with
        | `Assoc _ as c -> parse_filterable_preference c
        | _ -> empty_filterable);
      quote =
        (match prefs |> member "quote" with
        | `Assoc _ as c -> parse_filterable_preference c
        | _ -> empty_filterable);
      reply =
        (match prefs |> member "reply" with
        | `Assoc _ as c -> parse_filterable_preference c
        | _ -> empty_filterable);
      repost =
        (match prefs |> member "repost" with
        | `Assoc _ as c -> parse_filterable_preference c
        | _ -> empty_filterable);
      repost_via_repost =
        (match prefs |> member "repostViaRepost" with
        | `Assoc _ as c -> parse_filterable_preference c
        | _ -> empty_filterable);
      starterpack_joined =
        (match prefs |> member "starterpackJoined" with
        | `Assoc _ as c -> parse_preference c
        | _ -> empty_preference);
      subscribed_post =
        (match prefs |> member "subscribedPost" with
        | `Assoc _ as c -> parse_preference c
        | _ -> empty_preference);
      unverified =
        (match prefs |> member "unverified" with
        | `Assoc _ as c -> parse_preference c
        | _ -> empty_preference);
      verified =
        (match prefs |> member "verified" with
        | `Assoc _ as c -> parse_preference c
        | _ -> empty_preference);
      original = prefs;
    }

  let filterable_to_json (p : filterable_preference) : Yojson.Safe.t =
    `Assoc
      [
        ("include", `String p.include_);
        ("list", `Bool p.list);
        ("push", `Bool p.push);
      ]

  let preference_to_json (p : preference) : Yojson.Safe.t =
    `Assoc [ ("list", `Bool p.list); ("push", `Bool p.push) ]

  let chat_preference_to_json (p : chat_preference) : Yojson.Safe.t =
    `Assoc [ ("include", `String p.include_); ("push", `Bool p.push) ]

  let preferences_to_json (p : preferences) : Yojson.Safe.t =
    `Assoc
      [
        ("chat", chat_preference_to_json p.chat);
        ("follow", filterable_to_json p.follow);
        ("like", filterable_to_json p.like);
        ("likeViaRepost", filterable_to_json p.like_via_repost);
        ("mention", filterable_to_json p.mention);
        ("quote", filterable_to_json p.quote);
        ("reply", filterable_to_json p.reply);
        ("repost", filterable_to_json p.repost);
        ("repostViaRepost", filterable_to_json p.repost_via_repost);
        ("starterpackJoined", preference_to_json p.starterpack_joined);
        ("subscribedPost", preference_to_json p.subscribed_post);
        ("unverified", preference_to_json p.unverified);
        ("verified", preference_to_json p.verified);
      ]

  (** Notification preferences via [app.bsky.notification.getPreferences]. *)
  let get_preferences (s : Session.session) : preferences =
    Client.Client.get_json ~session:s "app.bsky.notification.getPreferences" []
    |> parse_preferences

  (** JSON body for [app.bsky.notification.putPreferences] (v1). *)
  let put_preferences_body ~priority : Yojson.Safe.t =
    `Assoc [ ("priority", `Bool priority) ]

  (** Set [priority] via [app.bsky.notification.putPreferences]. *)
  let put_preferences (s : Session.session) ~priority () : unit =
    ignore
      (Client.Client.post_json ~session:s "app.bsky.notification.putPreferences"
         (Yojson.Safe.to_string (put_preferences_body ~priority)))

  (** Replace notification preferences via
      [app.bsky.notification.putPreferencesV2]. *)
  let put_preferences_v2 (s : Session.session) (prefs : preferences) :
      preferences =
    Client.Client.post_json ~session:s "app.bsky.notification.putPreferencesV2"
      (Yojson.Safe.to_string (preferences_to_json prefs))
    |> parse_preferences

  let parse_activity_subscription json : activity_subscription =
    {
      post =
        (match Yojson.Safe.Util.member "post" json with
        | `Bool b -> b
        | _ -> false);
      reply =
        (match Yojson.Safe.Util.member "reply" json with
        | `Bool b -> b
        | _ -> false);
    }

  let activity_subscription_to_json (a : activity_subscription) : Yojson.Safe.t
      =
    `Assoc [ ("post", `Bool a.post); ("reply", `Bool a.reply) ]

  (** JSON body for [app.bsky.notification.putActivitySubscription]. *)
  let put_activity_subscription_body ~subject
      ~(activity_subscription : activity_subscription) : Yojson.Safe.t =
    `Assoc
      [
        ("subject", `String subject);
        ( "activitySubscription",
          activity_subscription_to_json activity_subscription );
      ]

  let parse_activity_subscription_page json : activity_subscription_page =
    let open Yojson.Safe.Util in
    {
      cursor =
        (match json |> member "cursor" with `String s -> Some s | _ -> None);
      subscriptions =
        (match json |> member "subscriptions" with
        | `List xs -> List.map Actor.parse_short_profile xs
        | _ -> []);
    }

  (** Query-string pairs for
      [app.bsky.notification.listActivitySubscriptions]. Currently
      sent fields only: optional [limit] / [cursor]. *)
  let list_activity_subscriptions_body ?limit ?cursor () :
      (string * string) list =
    Client.Client.opt_int "limit" limit @ Client.Client.opt_pair "cursor" cursor

  (** Activity subscriptions via
      [app.bsky.notification.listActivitySubscriptions]. Optional
      [limit] / [cursor] map to the lexicon query. Shares
      [list_activity_subscriptions_body]. *)
  let list_activity_subscriptions (s : Session.session) ?limit ?cursor () :
      activity_subscription_page =
    Client.Client.get_json ~session:s
      "app.bsky.notification.listActivitySubscriptions"
      (list_activity_subscriptions_body ?limit ?cursor ())
    |> parse_activity_subscription_page

  (** Put an activity subscription for [subject] via
      [app.bsky.notification.putActivitySubscription]. *)
  let put_activity_subscription (s : Session.session) ~subject
      ~(activity_subscription : activity_subscription) () :
      string * activity_subscription option =
    let json =
      Client.Client.post_json ~session:s
        "app.bsky.notification.putActivitySubscription"
        (Yojson.Safe.to_string
           (put_activity_subscription_body ~subject ~activity_subscription))
    in
    let open Yojson.Safe.Util in
    ( (match json |> member "subject" with `String s -> s | _ -> subject),
      match json |> member "activitySubscription" with
      | `Assoc _ as a -> Some (parse_activity_subscription a)
      | _ -> None )

  (** JSON body for [app.bsky.notification.registerPush]. Required
      [serviceDid] / [token] / [platform] / [appId]; optional
      [ageRestricted]. *)
  let register_push_body ~service_did ~token ~platform ~app_id ?age_restricted
      () : Yojson.Safe.t =
    let fields =
      [
        ("serviceDid", `String service_did);
        ("token", `String token);
        ("platform", `String platform);
        ("appId", `String app_id);
      ]
      @
      match age_restricted with
      | Some b -> [ ("ageRestricted", `Bool b) ]
      | None -> []
    in
    `Assoc fields

  (** JSON body for [app.bsky.notification.unregisterPush]. *)
  let unregister_push_body ~service_did ~token ~platform ~app_id () :
      Yojson.Safe.t =
    `Assoc
      [
        ("serviceDid", `String service_did);
        ("token", `String token);
        ("platform", `String platform);
        ("appId", `String app_id);
      ]

  (** Register a push token via [app.bsky.notification.registerPush].
      Client wrapper for a hosted push service; this library does not
      send APNs/FCM or invent a [serviceDid]. Optional [age_restricted]
      maps to the lexicon body. Optional [proxy] / [ATP_PUSH_DID] send
      [atproto-proxy]. Shares [register_push_body]. *)
  let register_push (s : Session.session) ?proxy ~service_did ~token ~platform
      ~app_id ?age_restricted () : unit =
    ignore
      (Client.Client.post_json ~session:s
         ~extra:(push_proxy_headers ?proxy ())
         "app.bsky.notification.registerPush"
         (Yojson.Safe.to_string
            (register_push_body ~service_did ~token ~platform ~app_id
               ?age_restricted ())))

  (** Unregister a push token via [app.bsky.notification.unregisterPush].
      Client wrapper for a hosted push service; this library does not
      send push or fake a live hop. Optional [proxy] / [ATP_PUSH_DID]
      send [atproto-proxy] (some PDS builds do not route
      [unregisterPush] to [\#bsky_notif] themselves). Shares
      [unregister_push_body]. *)
  let unregister_push (s : Session.session) ?proxy ~service_did ~token ~platform
      ~app_id () : unit =
    ignore
      (Client.Client.post_json ~session:s
         ~extra:(push_proxy_headers ?proxy ())
         "app.bsky.notification.unregisterPush"
         (Yojson.Safe.to_string
            (unregister_push_body ~service_did ~token ~platform ~app_id ())))

  (** [app.bsky.notification.getGroupedNotifications] [feed] knownValues. *)
  let grouped_feed_all = "all"

  let grouped_feed_people_i_follow = "people-i-follow"
  let grouped_feed_conversations = "conversations"
  let grouped_feed_followers = "followers"
  let grouped_feed_activity = "activity"

  (* likeGroup / repostGroup ([via_repost] = None) and likeViaRepostGroup /
     repostViaRepostGroup: one post, many actors (DIDs, newest first). *)
  type grouped_post_group = {
    post : string;
    via_repost : string option;
    actors : string list;
  }

  (* multiPost*Item: one post (and, for the via-repost kinds, the
     requesting account's repost it was reached through). *)
  type grouped_multi_post_item = { post : string; via_repost : string option }

  (* multiPostLikeGroup / multiPostRepostGroup and their via-repost
     siblings: one actor, many posts. *)
  type grouped_multi_post_group = {
    actor : string;
    items : grouped_multi_post_item list;
  }

  (* followItem / followBackNotification / verifiedNotification /
     unverifiedNotification / starterPackJoinedNotification /
     contactMatchNotification: an actor DID plus optional starter pack. *)
  type grouped_actor = { actor : string; starter_pack : string option }

  (* subscribedPostItem. *)
  type grouped_subscribed_post = {
    actor : string;
    post : string;
    parent : string option;
  }

  (* generatorLikeGroup. *)
  type grouped_generator_like = { generator : string; actors : string list }

  (* replyNotification / quoteNotification / mentionNotification. *)
  type grouped_post_ref = { post : string; parent : string option }

  type grouped_kind =
    [ `Like of grouped_post_group
    | `Repost of grouped_post_group
    | `Like_via_repost of grouped_post_group
    | `Repost_via_repost of grouped_post_group
    | `Multi_post_like of grouped_multi_post_group
    | `Multi_post_repost of grouped_multi_post_group
    | `Multi_post_like_via_repost of grouped_multi_post_group
    | `Multi_post_repost_via_repost of grouped_multi_post_group
    | `Follow of grouped_actor list
    | `Subscribed_post of grouped_subscribed_post list
    | `Generator_like of grouped_generator_like
    | `Reply of grouped_post_ref
    | `Quote of grouped_post_ref
    | `Mention of grouped_post_ref
    | `Follow_back of grouped_actor
    | `Verified of grouped_actor
    | `Unverified of grouped_actor
    | `Starter_pack_joined of grouped_actor
    | `Contact_match of grouped_actor
    | `Unknown of Yojson.Safe.t ]
  (** [app.bsky.notification.getGroupedNotifications#group] [kind]
      union. Unrecognised kinds stay [`Unknown] with the raw object, as
      the lexicon asks clients to ignore them. *)

  type grouped_notification = {
    id : string;
    is_read : bool;
    indexed_at : string;
    count : int;
    kind : grouped_kind;
  }

  type grouped_related_view =
    [ `Profile of Actor.short_profile
    | `Post of Yojson.Safe.t
    | `Blocked_post of Yojson.Safe.t
    | `Not_found_post of Yojson.Safe.t
    | `Generator of Yojson.Safe.t
    | `Starter_pack of Yojson.Safe.t
    | `Unknown of Yojson.Safe.t ]
  (** One [relatedViews] entry. Profiles ([profileViewBasic]) are parsed;
      feed / graph views stay raw JSON (keyed by [uri]) because
      [Notification] sits below [Feed] / [Graph] in the module graph. *)

  type grouped_notifications = {
    cursor : string option;
    groups : grouped_notification list;
    seen_at : string option;
    related_views : grouped_related_view list;
  }

  let grouped_ends_with suffix s =
    let n = String.length s and m = String.length suffix in
    n >= m && String.sub s (n - m) m = suffix

  let grouped_type json =
    match Yojson.Safe.Util.member "$type" json with `String s -> s | _ -> ""

  let grouped_items json =
    match Yojson.Safe.Util.member "items" json with
    | `List xs -> List.filter (function `Assoc _ -> true | _ -> false) xs
    | _ -> []

  let parse_grouped_actor json : grouped_actor =
    {
      actor = Client.Client.string_member json "actor";
      starter_pack = Client.Client.string_opt json "starterPack";
    }

  let parse_grouped_post_group json : grouped_post_group =
    {
      post = Client.Client.string_member json "post";
      via_repost = Client.Client.string_opt json "viaRepost";
      actors =
        List.map
          (fun i -> Client.Client.string_member i "actor")
          (grouped_items json);
    }

  let parse_grouped_multi_post_item json : grouped_multi_post_item =
    {
      post = Client.Client.string_member json "post";
      via_repost = Client.Client.string_opt json "viaRepost";
    }

  let parse_grouped_multi_post_group json : grouped_multi_post_group =
    {
      actor = Client.Client.string_member json "actor";
      items = List.map parse_grouped_multi_post_item (grouped_items json);
    }

  let parse_grouped_subscribed_post json : grouped_subscribed_post =
    {
      actor = Client.Client.string_member json "actor";
      post = Client.Client.string_member json "post";
      parent = Client.Client.string_opt json "parent";
    }

  let parse_grouped_post_ref json : grouped_post_ref =
    {
      post = Client.Client.string_member json "post";
      parent = Client.Client.string_opt json "parent";
    }

  let parse_grouped_generator_like json : grouped_generator_like =
    {
      generator = Client.Client.string_member json "generator";
      actors =
        List.map
          (fun i -> Client.Client.string_member i "actor")
          (grouped_items json);
    }

  (** Parse a [group.kind] union member by its [$type] suffix. *)
  let parse_grouped_kind json : grouped_kind =
    let ty = grouped_type json in
    let is name = grouped_ends_with ("#" ^ name) ty in
    if is "likeGroup" then `Like (parse_grouped_post_group json)
    else if is "repostGroup" then `Repost (parse_grouped_post_group json)
    else if is "likeViaRepostGroup" then
      `Like_via_repost (parse_grouped_post_group json)
    else if is "repostViaRepostGroup" then
      `Repost_via_repost (parse_grouped_post_group json)
    else if is "multiPostLikeGroup" then
      `Multi_post_like (parse_grouped_multi_post_group json)
    else if is "multiPostRepostGroup" then
      `Multi_post_repost (parse_grouped_multi_post_group json)
    else if is "multiPostLikeViaRepostGroup" then
      `Multi_post_like_via_repost (parse_grouped_multi_post_group json)
    else if is "multiPostRepostViaRepostGroup" then
      `Multi_post_repost_via_repost (parse_grouped_multi_post_group json)
    else if is "followGroup" then
      `Follow (List.map parse_grouped_actor (grouped_items json))
    else if is "subscribedPostGroup" then
      `Subscribed_post
        (List.map parse_grouped_subscribed_post (grouped_items json))
    else if is "generatorLikeGroup" then
      `Generator_like (parse_grouped_generator_like json)
    else if is "replyNotification" then `Reply (parse_grouped_post_ref json)
    else if is "quoteNotification" then `Quote (parse_grouped_post_ref json)
    else if is "mentionNotification" then `Mention (parse_grouped_post_ref json)
    else if is "followBackNotification" then
      `Follow_back (parse_grouped_actor json)
    else if is "verifiedNotification" then `Verified (parse_grouped_actor json)
    else if is "unverifiedNotification" then
      `Unverified (parse_grouped_actor json)
    else if is "starterPackJoinedNotification" then
      `Starter_pack_joined (parse_grouped_actor json)
    else if is "contactMatchNotification" then
      `Contact_match (parse_grouped_actor json)
    else `Unknown json

  let parse_grouped_notification json : grouped_notification =
    {
      id = Client.Client.string_member json "id";
      is_read = Client.Client.bool_member json "isRead";
      indexed_at = Client.Client.string_member json "indexedAt";
      count = Client.Client.int_member json "count";
      kind = parse_grouped_kind (Yojson.Safe.Util.member "kind" json);
    }

  (** Parse one [relatedViews] union member by its [$type] suffix. *)
  let parse_grouped_related_view json : grouped_related_view =
    let ty = grouped_type json in
    let is name = grouped_ends_with ("#" ^ name) ty in
    if is "profileViewBasic" then
      match Yojson.Safe.Util.member "did" json with
      | `String _ -> `Profile (Actor.parse_short_profile json)
      | _ -> `Unknown json
    else if is "postView" then `Post json
    else if is "blockedPost" then `Blocked_post json
    else if is "notFoundPost" then `Not_found_post json
    else if is "generatorView" then `Generator json
    else if is "starterPackViewBasic" then `Starter_pack json
    else `Unknown json

  (** Lookup key of a related view: the DID for a profile, otherwise the
      view's [uri]. Groups reference related views by these values. *)
  let grouped_related_view_key (v : grouped_related_view) : string option =
    match v with
    | `Profile p -> Some p.did
    | `Post j
    | `Blocked_post j
    | `Not_found_post j
    | `Generator j
    | `Starter_pack j
    | `Unknown j ->
        Client.Client.string_opt j "uri"

  (** Parse [app.bsky.notification.getGroupedNotifications] output. Old or
      minimal responses leave [cursor] / [seen_at] [None] and
      [related_views] empty. *)
  let parse_grouped_notifications json : grouped_notifications =
    {
      cursor = Client.Client.string_opt json "cursor";
      groups =
        List.map parse_grouped_notification
          (Client.Client.list_member json "groups");
      seen_at = Client.Client.string_opt json "seenAt";
      related_views =
        List.filter_map
          (function
            | `Assoc _ as v -> Some (parse_grouped_related_view v) | _ -> None)
          (Client.Client.list_member json "relatedViews");
    }

  (** Query-string pairs for
      [app.bsky.notification.getGroupedNotifications]. Currently sent
      fields only: optional [feed] (see [grouped_feed_all] and siblings) /
      [limit] / [cursor]. *)
  let get_grouped_notifications_body ?feed ?limit ?cursor () :
      (string * string) list =
    Client.Client.opt_pair "feed" feed
    @ Client.Client.opt_int "limit" limit
    @ Client.Client.opt_pair "cursor" cursor

  (** Pre-grouped notifications for the session via
      [app.bsky.notification.getGroupedNotifications] (session required).
      Optional [feed] / [limit] / [cursor] map to the lexicon query.
      Upstream marks this endpoint UNSTABLE; it supersedes
      [listNotifications]. *)
  let get_grouped_notifications (s : Session.session) ?feed ?limit ?cursor () :
      grouped_notifications =
    Client.Client.get_json ~session:s
      "app.bsky.notification.getGroupedNotifications"
      (get_grouped_notifications_body ?feed ?limit ?cursor ())
    |> parse_grouped_notifications
end
