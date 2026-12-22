open Session
open Client
open Actor
open Graph
open Feed

(** app.bsky.unspecced — public search skeletons, popular feeds, trends. *)
module Unspecced = struct
  type skeleton_post = { uri : string }
  type skeleton_actor = { did : string }
  type skeleton_starter_pack = { uri : string }

  type skeleton_posts = {
    cursor : string option;
    hits_total : int option;
    posts : skeleton_post list;
  }

  type skeleton_actors = {
    cursor : string option;
    hits_total : int option;
    actors : skeleton_actor list;
  }

  type skeleton_starter_packs = {
    cursor : string option;
    hits_total : int option;
    starter_packs : skeleton_starter_pack list;
  }

  type trending_topic = {
    topic : string;
    display_name : string option;
    description : string option;
    link : string;
  }

  type trending_topics = {
    topics : trending_topic list;
    suggested : trending_topic list;
  }

  type live_now = { did : string; domains : string list }

  type config = {
    check_email_confirmed : bool option;
    live_now : live_now list;
  }

  type generator_view = {
    uri : string;
    cid : string;
    did : string;
    display_name : string;
    description : string option;
    creator_did : string option;
    like_count : int option;
    indexed_at : string;
  }

  type generators = { cursor : string option; feeds : generator_view list }

  let parse_skeleton_post json : skeleton_post =
    { uri = Client.string_member json "uri" }

  let parse_skeleton_actor json : skeleton_actor =
    { did = Client.string_member json "did" }

  let parse_skeleton_starter_pack json : skeleton_starter_pack =
    { uri = Client.string_member json "uri" }

  let parse_skeleton_posts json : skeleton_posts =
    {
      cursor = Client.string_opt json "cursor";
      hits_total = Client.int_opt json "hitsTotal";
      posts = List.map parse_skeleton_post (Client.list_member json "posts");
    }

  let parse_skeleton_actors json : skeleton_actors =
    {
      cursor = Client.string_opt json "cursor";
      hits_total = Client.int_opt json "hitsTotal";
      actors = List.map parse_skeleton_actor (Client.list_member json "actors");
    }

  let parse_skeleton_starter_packs json : skeleton_starter_packs =
    {
      cursor = Client.string_opt json "cursor";
      hits_total = Client.int_opt json "hitsTotal";
      starter_packs =
        List.map parse_skeleton_starter_pack
          (Client.list_member json "starterPacks");
    }

  let parse_trending_topic json : trending_topic =
    {
      topic = Client.string_member json "topic";
      display_name = Client.string_opt json "displayName";
      description = Client.string_opt json "description";
      link = Client.string_member json "link";
    }

  let parse_trending_topics json : trending_topics =
    {
      topics = List.map parse_trending_topic (Client.list_member json "topics");
      suggested =
        List.map parse_trending_topic (Client.list_member json "suggested");
    }

  let parse_live_now json : live_now =
    {
      did = Client.string_member json "did";
      domains =
        List.filter_map
          (function `String s -> Some s | _ -> None)
          (Client.list_member json "domains");
    }

  let parse_config json : config =
    {
      check_email_confirmed = Client.bool_opt json "checkEmailConfirmed";
      live_now = List.map parse_live_now (Client.list_member json "liveNow");
    }

  let parse_generator_view json : generator_view =
    let creator_did =
      match Yojson.Safe.Util.member "creator" json with
      | `Assoc _ as c -> Client.string_opt c "did"
      | _ -> None
    in
    {
      uri = Client.string_member json "uri";
      cid = Client.string_member json "cid";
      did = Client.string_member json "did";
      display_name = Client.string_member json "displayName";
      description = Client.string_opt json "description";
      creator_did;
      like_count = Client.int_opt json "likeCount";
      indexed_at = Client.string_member json "indexedAt";
    }

  let parse_generators json : generators =
    {
      cursor = Client.string_opt json "cursor";
      feeds = List.map parse_generator_view (Client.list_member json "feeds");
    }

  (** Query-string pairs for [app.bsky.unspecced.searchPostsSkeleton].
      Currently sent fields only: required [q], optional [sort] / [since] /
      [until] / [mentions] / [author] / [lang] / [domain] / [url] /
      [viewer] / [limit] / [cursor]. *)
  let search_posts_skeleton_body ~q ?sort ?since ?until ?mentions ?author ?lang
      ?domain ?url ?viewer ?limit ?cursor () : (string * string) list =
    (("q", q) :: Client.opt_pair "sort" sort)
    @ Client.opt_pair "since" since
    @ Client.opt_pair "until" until
    @ Client.opt_pair "mentions" mentions
    @ Client.opt_pair "author" author
    @ Client.opt_pair "lang" lang
    @ Client.opt_pair "domain" domain
    @ Client.opt_pair "url" url
    @ Client.opt_pair "viewer" viewer
    @ Client.opt_int "limit" limit
    @ Client.opt_pair "cursor" cursor

  (** Query-string pairs for [app.bsky.unspecced.searchActorsSkeleton].
      Currently sent fields only: required [q], optional [viewer] /
      [typeahead] / [limit] / [cursor]. *)
  let search_actors_skeleton_body ~q ?viewer ?typeahead ?limit ?cursor () :
      (string * string) list =
    (("q", q) :: Client.opt_pair "viewer" viewer)
    @ Client.opt_bool "typeahead" typeahead
    @ Client.opt_int "limit" limit
    @ Client.opt_pair "cursor" cursor

  (** Query-string pairs for
      [app.bsky.unspecced.searchStarterPacksSkeleton]. Currently sent
      fields only: required [q], optional [viewer] / [limit] / [cursor]. *)
  let search_starter_packs_skeleton_body ~q ?viewer ?limit ?cursor () :
      (string * string) list =
    (("q", q) :: Client.opt_pair "viewer" viewer)
    @ Client.opt_int "limit" limit
    @ Client.opt_pair "cursor" cursor

  (** Post search skeleton via [app.bsky.unspecced.searchPostsSkeleton]. *)
  let search_posts_skeleton ?session ?host ~q ?sort ?since ?until ?mentions
      ?author ?lang ?domain ?url ?viewer ?limit ?cursor () : skeleton_posts =
    Client.get_json ?session ?host "app.bsky.unspecced.searchPostsSkeleton"
      (search_posts_skeleton_body ~q ?sort ?since ?until ?mentions ?author ?lang
         ?domain ?url ?viewer ?limit ?cursor ())
    |> parse_skeleton_posts

  (** Actor search skeleton via [app.bsky.unspecced.searchActorsSkeleton].
      Optional [viewer] / [typeahead] / [limit] / [cursor] map to the
      lexicon query. Works without a session against public AppView. *)
  let search_actors_skeleton ?session ?host ~q ?viewer ?typeahead ?limit ?cursor
      () : skeleton_actors =
    Client.get_json ?session ?host "app.bsky.unspecced.searchActorsSkeleton"
      (search_actors_skeleton_body ~q ?viewer ?typeahead ?limit ?cursor ())
    |> parse_skeleton_actors

  (** Starter pack search skeleton via
      [app.bsky.unspecced.searchStarterPacksSkeleton]. Optional [viewer] /
      [limit] / [cursor] map to the lexicon query. Works without a session
      against public AppView. *)
  let search_starter_packs_skeleton ?session ?host ~q ?viewer ?limit ?cursor ()
      : skeleton_starter_packs =
    Client.get_json ?session ?host
      "app.bsky.unspecced.searchStarterPacksSkeleton"
      (search_starter_packs_skeleton_body ~q ?viewer ?limit ?cursor ())
    |> parse_skeleton_starter_packs

  (** Trending topics via [app.bsky.unspecced.getTrendingTopics]. *)
  let get_trending_topics ?session ?host ?viewer ?limit () : trending_topics =
    Client.get_json ?session ?host "app.bsky.unspecced.getTrendingTopics"
      (Client.opt_pair "viewer" viewer @ Client.opt_int "limit" limit)
    |> parse_trending_topics

  (** Runtime config via [app.bsky.unspecced.getConfig]. Works without a
      session against public AppView. *)
  let get_config ?session ?host () : config =
    Client.get_json ?session ?host "app.bsky.unspecced.getConfig" []
    |> parse_config

  (** Popular feed generators via
      [app.bsky.unspecced.getPopularFeedGenerators]. Optional [query] /
      [limit] / [cursor] map to the lexicon query. Works without a session
      against public AppView. *)
  let get_popular_feed_generators ?session ?host ?query ?limit ?cursor () :
      generators =
    Client.get_json ?session ?host "app.bsky.unspecced.getPopularFeedGenerators"
      (Client.opt_pair "query" query
      @ Client.opt_int "limit" limit
      @ Client.opt_pair "cursor" cursor)
    |> parse_generators

  type tagged_suggestion = {
    tag : string;
    subject_type : string;
    subject : string;
  }

  type tagged_suggestions = { suggestions : tagged_suggestion list }

  type age_assurance_state = {
    status : string;
    last_initiated_at : string option;
  }

  type skeleton_trend = {
    topic : string;
    display_name : string;
    description : string option;
    link : string;
    started_at : string;
    post_count : int;
    status : string option;
    category : string option;
    dids : string list;
  }

  type trend_view = {
    topic : string;
    display_name : string;
    description : string option;
    link : string;
    started_at : string;
    post_count : int;
    status : string option;
    category : string option;
    actor_dids : string list;
  }

  type trends = { trends : trend_view list; rec_id_str : string option }

  type trends_skeleton = {
    trends : skeleton_trend list;
    rec_id_str : string option;
  }

  type suggestions_skeleton = {
    cursor : string option;
    actors : skeleton_actor list;
    relative_to_did : string option;
    rec_id : int option;
    rec_id_str : string option;
  }

  type suggested_users = {
    actors : Actor.short_profile list;
    rec_id : string option;
    rec_id_str : string option;
  }

  type suggested_feeds = {
    feeds : generator_view list;
    rec_id_str : string option;
  }

  type suggested_starter_packs = {
    starter_packs : Graph.starter_pack list;
    rec_id_str : string option;
  }

  type uri_skeleton = { uris : string list; rec_id_str : string option }

  type did_skeleton = {
    dids : string list;
    rec_id : string option;
    rec_id_str : string option;
  }

  type thread_item_post = {
    post : Feed.post;
    more_parents : bool;
    more_replies : int;
    op_thread : bool;
    op_thread_post_index : int option;
    op_thread_post_count : int option;
    hidden_by_threadgate : bool;
    muted_by_viewer : bool;
  }

  type thread_item_blocked = { author_did : string option }

  type thread_item_value =
    [ `Post of thread_item_post
    | `No_unauthenticated
    | `Not_found
    | `Blocked of thread_item_blocked
    | `Unknown of Yojson.Safe.t ]

  type thread_item = { uri : string; depth : int; value : thread_item_value }

  type thread_v2 = {
    thread : thread_item list;
    threadgate : Yojson.Safe.t option;
    has_other_replies : bool;
  }

  type thread_other_v2 = { thread : thread_item list }

  let parse_tagged_suggestion json : tagged_suggestion =
    {
      tag = Client.string_member json "tag";
      subject_type = Client.string_member json "subjectType";
      subject = Client.string_member json "subject";
    }

  let parse_tagged_suggestions json : tagged_suggestions =
    {
      suggestions =
        List.map parse_tagged_suggestion (Client.list_member json "suggestions");
    }

  let parse_age_assurance_state json : age_assurance_state =
    {
      status = Client.string_member json "status";
      last_initiated_at = Client.string_opt json "lastInitiatedAt";
    }

  let string_list json field =
    List.filter_map
      (function `String s -> Some s | _ -> None)
      (Client.list_member json field)

  let parse_skeleton_trend json : skeleton_trend =
    {
      topic = Client.string_member json "topic";
      display_name = Client.string_member json "displayName";
      description = Client.string_opt json "description";
      link = Client.string_member json "link";
      started_at = Client.string_member json "startedAt";
      post_count = Client.int_member json "postCount";
      status = Client.string_opt json "status";
      category = Client.string_opt json "category";
      dids = string_list json "dids";
    }

  let parse_trend_view json : trend_view =
    let actor_dids =
      List.filter_map
        (function
          | `Assoc _ as a -> Client.string_opt a "did"
          | `String s -> Some s
          | _ -> None)
        (Client.list_member json "actors")
    in
    {
      topic = Client.string_member json "topic";
      display_name = Client.string_member json "displayName";
      description = Client.string_opt json "description";
      link = Client.string_member json "link";
      started_at = Client.string_member json "startedAt";
      post_count = Client.int_member json "postCount";
      status = Client.string_opt json "status";
      category = Client.string_opt json "category";
      actor_dids;
    }

  let parse_trends json : trends =
    {
      trends = List.map parse_trend_view (Client.list_member json "trends");
      rec_id_str = Client.string_opt json "recIdStr";
    }

  let parse_trends_skeleton json : trends_skeleton =
    {
      trends = List.map parse_skeleton_trend (Client.list_member json "trends");
      rec_id_str = Client.string_opt json "recIdStr";
    }

  let parse_suggestions_skeleton json : suggestions_skeleton =
    {
      cursor = Client.string_opt json "cursor";
      actors = List.map parse_skeleton_actor (Client.list_member json "actors");
      relative_to_did = Client.string_opt json "relativeToDid";
      rec_id = Client.int_opt json "recId";
      rec_id_str = Client.string_opt json "recIdStr";
    }

  let parse_suggested_users json : suggested_users =
    {
      actors =
        List.map Actor.parse_short_profile (Client.list_member json "actors");
      rec_id =
        (match Yojson.Safe.Util.member "recId" json with
        | `String s -> Some s
        | `Int n -> Some (string_of_int n)
        | _ -> None);
      rec_id_str = Client.string_opt json "recIdStr";
    }

  let parse_suggested_feeds json : suggested_feeds =
    {
      feeds = List.map parse_generator_view (Client.list_member json "feeds");
      rec_id_str = Client.string_opt json "recIdStr";
    }

  let parse_suggested_starter_packs json : suggested_starter_packs =
    {
      starter_packs =
        List.map Graph.parse_starter_pack
          (Client.list_member json "starterPacks");
      rec_id_str = Client.string_opt json "recIdStr";
    }

  let parse_uri_list json field : uri_skeleton =
    {
      uris = string_list json field;
      rec_id_str = Client.string_opt json "recIdStr";
    }

  let parse_did_skeleton json : did_skeleton =
    {
      dids = string_list json "dids";
      rec_id =
        (match Yojson.Safe.Util.member "recId" json with
        | `String s -> Some s
        | `Int n -> Some (string_of_int n)
        | _ -> None);
      rec_id_str = Client.string_opt json "recIdStr";
    }

  let ends_with suffix s =
    let n = String.length s and m = String.length suffix in
    n >= m && String.sub s (n - m) m = suffix

  let parse_thread_item_post json : thread_item_post =
    let post =
      match Yojson.Safe.Util.member "post" json with
      | `Assoc _ as p -> Feed.parse_post p
      | _ -> Feed.parse_post json
    in
    {
      post;
      more_parents = Client.bool_member json "moreParents";
      more_replies = Client.int_member json "moreReplies";
      op_thread = Client.bool_member json "opThread";
      op_thread_post_index = Client.int_opt json "opThreadPostIndex";
      op_thread_post_count = Client.int_opt json "opThreadPostCount";
      hidden_by_threadgate = Client.bool_member json "hiddenByThreadgate";
      muted_by_viewer = Client.bool_member json "mutedByViewer";
    }

  let parse_thread_item_value json : thread_item_value =
    let ty = Client.string_opt json "$type" |> Option.value ~default:"" in
    if ends_with "threadItemPost" ty then `Post (parse_thread_item_post json)
    else if ends_with "threadItemNoUnauthenticated" ty then `No_unauthenticated
    else if ends_with "threadItemNotFound" ty then `Not_found
    else if ends_with "threadItemBlocked" ty then
      let author_did =
        match Yojson.Safe.Util.member "author" json with
        | `Assoc _ as a -> Client.string_opt a "did"
        | _ -> None
      in
      `Blocked { author_did }
    else if
      match Yojson.Safe.Util.member "post" json with
      | `Assoc _ -> true
      | _ -> false
    then `Post (parse_thread_item_post json)
    else `Unknown json

  let parse_thread_item json : thread_item =
    {
      uri = Client.string_member json "uri";
      depth = Client.int_member json "depth";
      value =
        (match Yojson.Safe.Util.member "value" json with
        | `Assoc _ as v -> parse_thread_item_value v
        | _ -> parse_thread_item_value json);
    }

  let parse_thread_v2 json : thread_v2 =
    {
      thread = List.map parse_thread_item (Client.list_member json "thread");
      threadgate =
        (match Yojson.Safe.Util.member "threadgate" json with
        | `Assoc _ as g -> Some g
        | _ -> None);
      has_other_replies = Client.bool_member json "hasOtherReplies";
    }

  let parse_thread_other_v2 json : thread_other_v2 =
    { thread = List.map parse_thread_item (Client.list_member json "thread") }

  (** Tagged suggestions via [app.bsky.unspecced.getTaggedSuggestions].
      Works without a session against public AppView. *)
  let get_tagged_suggestions ?session ?host () : tagged_suggestions =
    Client.get_json ?session ?host "app.bsky.unspecced.getTaggedSuggestions" []
    |> parse_tagged_suggestions

  (** Age-assurance state via [app.bsky.unspecced.getAgeAssuranceState]
      (session required). *)
  let get_age_assurance_state (s : Session.session) : age_assurance_state =
    Client.get_json ~session:s "app.bsky.unspecced.getAgeAssuranceState" []
    |> parse_age_assurance_state

  (** JSON body for [app.bsky.unspecced.initAgeAssurance]. *)
  let init_age_assurance_body ~email ~language ~country_code : Yojson.Safe.t =
    `Assoc
      [
        ("email", `String email);
        ("language", `String language);
        ("countryCode", `String country_code);
      ]

  (** Start age assurance via [app.bsky.unspecced.initAgeAssurance]
      (session required). *)
  let init_age_assurance (s : Session.session) ~email ~language ~country_code ()
      : age_assurance_state =
    Client.post_json ~session:s "app.bsky.unspecced.initAgeAssurance"
      (Yojson.Safe.to_string
         (init_age_assurance_body ~email ~language ~country_code))
    |> parse_age_assurance_state

  (** Trends via [app.bsky.unspecced.getTrends]. Optional [limit] maps to
      the lexicon query. Works without a session against public AppView. *)
  let get_trends ?session ?host ?limit () : trends =
    Client.get_json ?session ?host "app.bsky.unspecced.getTrends"
      (Client.opt_int "limit" limit)
    |> parse_trends

  (** Trend skeleton via [app.bsky.unspecced.getTrendsSkeleton]. Optional
      [viewer] / [limit] map to the lexicon query. Works without a session
      against public AppView. *)
  let get_trends_skeleton ?session ?host ?viewer ?limit () : trends_skeleton =
    Client.get_json ?session ?host "app.bsky.unspecced.getTrendsSkeleton"
      (Client.opt_pair "viewer" viewer @ Client.opt_int "limit" limit)
    |> parse_trends_skeleton

  (** Query-string pairs for [app.bsky.unspecced.getSuggestionsSkeleton].
      Currently sent fields only: optional [viewer] / [limit] / [cursor] /
      [relativeToDid]. *)
  let get_suggestions_skeleton_body ?viewer ?limit ?cursor ?relative_to_did () :
      (string * string) list =
    Client.opt_pair "viewer" viewer
    @ Client.opt_int "limit" limit
    @ Client.opt_pair "cursor" cursor
    @ Client.opt_pair "relativeToDid" relative_to_did

  (** Suggested-actor skeleton via
      [app.bsky.unspecced.getSuggestionsSkeleton]. Optional [viewer] /
      [limit] / [cursor] / [relative_to_did] map to the lexicon query.
      Works without a session against public AppView. *)
  let get_suggestions_skeleton ?session ?host ?viewer ?limit ?cursor
      ?relative_to_did () : suggestions_skeleton =
    Client.get_json ?session ?host "app.bsky.unspecced.getSuggestionsSkeleton"
      (get_suggestions_skeleton_body ?viewer ?limit ?cursor ?relative_to_did ())
    |> parse_suggestions_skeleton

  (** Suggested feeds via [app.bsky.unspecced.getSuggestedFeeds]. Optional
      [limit] maps to the lexicon query. Works without a session against
      public AppView. *)
  let get_suggested_feeds ?session ?host ?limit () : suggested_feeds =
    Client.get_json ?session ?host "app.bsky.unspecced.getSuggestedFeeds"
      (Client.opt_int "limit" limit)
    |> parse_suggested_feeds

  (** Suggested-feed skeleton via
      [app.bsky.unspecced.getSuggestedFeedsSkeleton]. Optional [viewer] /
      [limit] map to the lexicon query. Works without a session against
      public AppView. *)
  let get_suggested_feeds_skeleton ?session ?host ?viewer ?limit () :
      uri_skeleton =
    Client.get_json ?session ?host
      "app.bsky.unspecced.getSuggestedFeedsSkeleton"
      (Client.opt_pair "viewer" viewer @ Client.opt_int "limit" limit)
    |> fun json -> parse_uri_list json "feeds"

  (** Query-string pairs for [app.bsky.unspecced.getSuggestedUsers] and the
      onboarding / explore / seeMore siblings. Currently sent fields only:
      optional [category] / [limit]. *)
  let get_suggested_users_body ?category ?limit () : (string * string) list =
    Client.opt_pair "category" category @ Client.opt_int "limit" limit

  (** Query-string pairs for
      [app.bsky.unspecced.getSuggestedUsersSkeleton] and the onboarding /
      explore / seeMore skeleton siblings. Currently sent fields only:
      optional [viewer] / [category] / [limit]. *)
  let get_suggested_users_skeleton_body ?viewer ?category ?limit () :
      (string * string) list =
    Client.opt_pair "viewer" viewer
    @ Client.opt_pair "category" category
    @ Client.opt_int "limit" limit

  (** Suggested users via [app.bsky.unspecced.getSuggestedUsers]. Optional
      [category] / [limit] map to the lexicon query. Works without a
      session against public AppView. *)
  let get_suggested_users ?session ?host ?category ?limit () : suggested_users =
    Client.get_json ?session ?host "app.bsky.unspecced.getSuggestedUsers"
      (get_suggested_users_body ?category ?limit ())
    |> parse_suggested_users

  (** Suggested-user skeleton via
      [app.bsky.unspecced.getSuggestedUsersSkeleton]. Optional [viewer] /
      [category] / [limit] map to the lexicon query. Works without a
      session against public AppView. *)
  let get_suggested_users_skeleton ?session ?host ?viewer ?category ?limit () :
      did_skeleton =
    Client.get_json ?session ?host
      "app.bsky.unspecced.getSuggestedUsersSkeleton"
      (get_suggested_users_skeleton_body ?viewer ?category ?limit ())
    |> parse_did_skeleton

  (** Suggested starter packs via
      [app.bsky.unspecced.getSuggestedStarterPacks], with the [rec_id_str]
      to use when submitting recommendation events. Optional [limit] maps
      to the lexicon query. Works without a session against public
      AppView. *)
  let get_suggested_starter_packs_page ?session ?host ?limit () :
      suggested_starter_packs =
    Client.get_json ?session ?host "app.bsky.unspecced.getSuggestedStarterPacks"
      (Client.opt_int "limit" limit)
    |> parse_suggested_starter_packs

  (** [get_suggested_starter_packs_page], starter packs only. *)
  let get_suggested_starter_packs ?session ?host ?limit () :
      Graph.starter_pack list =
    (get_suggested_starter_packs_page ?session ?host ?limit ()).starter_packs

  (** Suggested starter-pack skeleton via
      [app.bsky.unspecced.getSuggestedStarterPacksSkeleton]. Optional
      [viewer] / [limit] map to the lexicon query. Works without a session
      against public AppView. *)
  let get_suggested_starter_packs_skeleton ?session ?host ?viewer ?limit () :
      uri_skeleton =
    Client.get_json ?session ?host
      "app.bsky.unspecced.getSuggestedStarterPacksSkeleton"
      (Client.opt_pair "viewer" viewer @ Client.opt_int "limit" limit)
    |> fun json -> parse_uri_list json "starterPacks"

  (** Onboarding suggested starter packs via
      [app.bsky.unspecced.getOnboardingSuggestedStarterPacks], with the
      [rec_id_str] to use when submitting recommendation events. Optional
      [limit] maps to the lexicon query. Works without a session against
      public AppView. *)
  let get_onboarding_suggested_starter_packs_page ?session ?host ?limit () :
      suggested_starter_packs =
    Client.get_json ?session ?host
      "app.bsky.unspecced.getOnboardingSuggestedStarterPacks"
      (Client.opt_int "limit" limit)
    |> parse_suggested_starter_packs

  (** [get_onboarding_suggested_starter_packs_page], starter packs only. *)
  let get_onboarding_suggested_starter_packs ?session ?host ?limit () :
      Graph.starter_pack list =
    (get_onboarding_suggested_starter_packs_page ?session ?host ?limit ())
      .starter_packs

  (** Onboarding suggested starter-pack skeleton via
      [app.bsky.unspecced.getOnboardingSuggestedStarterPacksSkeleton].
      Optional [viewer] / [limit] map to the lexicon query. Works without
      a session against public AppView. *)
  let get_onboarding_suggested_starter_packs_skeleton ?session ?host ?viewer
      ?limit () : uri_skeleton =
    Client.get_json ?session ?host
      "app.bsky.unspecced.getOnboardingSuggestedStarterPacksSkeleton"
      (Client.opt_pair "viewer" viewer @ Client.opt_int "limit" limit)
    |> fun json -> parse_uri_list json "starterPacks"

  (** Onboarding suggested users via
      [app.bsky.unspecced.getSuggestedOnboardingUsers]. Optional
      [category] / [limit] map to the lexicon query. Works without a
      session against public AppView. *)
  let get_suggested_onboarding_users ?session ?host ?category ?limit () :
      suggested_users =
    Client.get_json ?session ?host
      "app.bsky.unspecced.getSuggestedOnboardingUsers"
      (get_suggested_users_body ?category ?limit ())
    |> parse_suggested_users

  (** Onboarding suggested-user skeleton via
      [app.bsky.unspecced.getOnboardingSuggestedUsersSkeleton]. Optional
      [viewer] / [category] / [limit] map to the lexicon query. Works
      without a session against public AppView. *)
  let get_onboarding_suggested_users_skeleton ?session ?host ?viewer ?category
      ?limit () : did_skeleton =
    Client.get_json ?session ?host
      "app.bsky.unspecced.getOnboardingSuggestedUsersSkeleton"
      (get_suggested_users_skeleton_body ?viewer ?category ?limit ())
    |> parse_did_skeleton

  (** Discover suggested users via
      [app.bsky.unspecced.getSuggestedUsersForDiscover]. Optional [limit]
      maps to the lexicon query. Works without a session against public
      AppView. *)
  let get_suggested_users_for_discover ?session ?host ?limit () :
      suggested_users =
    Client.get_json ?session ?host
      "app.bsky.unspecced.getSuggestedUsersForDiscover"
      (Client.opt_int "limit" limit)
    |> parse_suggested_users

  (** Discover suggested-user skeleton via
      [app.bsky.unspecced.getSuggestedUsersForDiscoverSkeleton]. Optional
      [viewer] / [limit] map to the lexicon query. Works without a session
      against public AppView. *)
  let get_suggested_users_for_discover_skeleton ?session ?host ?viewer ?limit ()
      : did_skeleton =
    Client.get_json ?session ?host
      "app.bsky.unspecced.getSuggestedUsersForDiscoverSkeleton"
      (Client.opt_pair "viewer" viewer @ Client.opt_int "limit" limit)
    |> parse_did_skeleton

  (** Explore suggested users via
      [app.bsky.unspecced.getSuggestedUsersForExplore]. Optional
      [category] / [limit] map to the lexicon query. Works without a
      session against public AppView. *)
  let get_suggested_users_for_explore ?session ?host ?category ?limit () :
      suggested_users =
    Client.get_json ?session ?host
      "app.bsky.unspecced.getSuggestedUsersForExplore"
      (get_suggested_users_body ?category ?limit ())
    |> parse_suggested_users

  (** Explore suggested-user skeleton via
      [app.bsky.unspecced.getSuggestedUsersForExploreSkeleton]. Optional
      [viewer] / [category] / [limit] map to the lexicon query. Works
      without a session against public AppView. *)
  let get_suggested_users_for_explore_skeleton ?session ?host ?viewer ?category
      ?limit () : did_skeleton =
    Client.get_json ?session ?host
      "app.bsky.unspecced.getSuggestedUsersForExploreSkeleton"
      (get_suggested_users_skeleton_body ?viewer ?category ?limit ())
    |> parse_did_skeleton

  (** See-more suggested users via
      [app.bsky.unspecced.getSuggestedUsersForSeeMore]. Optional
      [category] / [limit] map to the lexicon query. Works without a
      session against public AppView. *)
  let get_suggested_users_for_see_more ?session ?host ?category ?limit () :
      suggested_users =
    Client.get_json ?session ?host
      "app.bsky.unspecced.getSuggestedUsersForSeeMore"
      (get_suggested_users_body ?category ?limit ())
    |> parse_suggested_users

  (** See-more suggested-user skeleton via
      [app.bsky.unspecced.getSuggestedUsersForSeeMoreSkeleton]. Optional
      [viewer] / [category] / [limit] map to the lexicon query. Works
      without a session against public AppView. *)
  let get_suggested_users_for_see_more_skeleton ?session ?host ?viewer ?category
      ?limit () : did_skeleton =
    Client.get_json ?session ?host
      "app.bsky.unspecced.getSuggestedUsersForSeeMoreSkeleton"
      (get_suggested_users_skeleton_body ?viewer ?category ?limit ())
    |> parse_did_skeleton

  (** Query-string pairs for [app.bsky.unspecced.getPostThreadV2]. Currently
      sent fields only: required [anchor], optional [above] / [below] /
      [branchingFactor] / [sort]. *)
  let get_post_thread_v2_body ~anchor ?above ?below ?branching_factor ?sort () :
      (string * string) list =
    (("anchor", anchor) :: Client.opt_bool "above" above)
    @ Client.opt_int "below" below
    @ Client.opt_int "branchingFactor" branching_factor
    @ Client.opt_pair "sort" sort

  (** Post thread (v2) via [app.bsky.unspecced.getPostThreadV2]. Optional
      [above] / [below] / [branching_factor] / [sort] map to the lexicon
      query. Works without a session against public AppView. *)
  let get_post_thread_v2 ?session ?host ~anchor ?above ?below ?branching_factor
      ?sort () : thread_v2 =
    Client.get_json ?session ?host "app.bsky.unspecced.getPostThreadV2"
      (get_post_thread_v2_body ~anchor ?above ?below ?branching_factor ?sort ())
    |> parse_thread_v2

  (** Additional thread replies (v2) via
      [app.bsky.unspecced.getPostThreadOtherV2]. Works without a session
      against public AppView. *)
  let get_post_thread_other_v2 ?session ?host ~anchor () : thread_other_v2 =
    Client.get_json ?session ?host "app.bsky.unspecced.getPostThreadOtherV2"
      [ ("anchor", anchor) ]
    |> parse_thread_other_v2

  (* Atmosphere (Standard.site articles, Grain galleries, Streamplace
     livestreams, curated apps). Hydrated [view] unions are
     [app.bsky.embed.external#view*] objects and Bluesky posts are
     [app.bsky.feed.defs#postView]; both stay raw [Yojson.Safe.t] here
     (with their [$type]) so callers can hand them to [Embed] / [Feed]. *)

  (* Skeleton item for getAtmosphereActivityRecommendations (#item) and
     getAtmosphereExplore{Article,Gallery}Recommendations (#article /
     #gallery, which carry no [feedContext]). *)
  type atmosphere_skeleton_item = { uri : string; feed_context : string option }

  type atmosphere_skeleton = {
    items : atmosphere_skeleton_item list;
    rec_id_str : string option;
  }

  (* getAtmosphereApps#appCard and getAtmosphereExploreTab#appCard. Every
     field is optional upstream; [banner] comes from the apps endpoint,
     [background_image] / [text_color] from the explore tab, and
     [overlay_color] (a "#rrggbb" string to show behind the avatar) from
     either. Upstream deprecates the explore tab's colours. *)
  type atmosphere_app_card = {
    id : string option;
    title : string option;
    description : string option;
    logo : string option;
    banner : string option;
    background_image : string option;
    overlay_color : string option;
    text_color : string option;
    url : string option;
    category : string option;
    profile : Actor.profile option;
  }

  type atmosphere_apps = { apps : atmosphere_app_card list }

  (* getAtmosphereExploreTab#articleItem / #publicationItem / #galleryItem
     / #livestreamItem. Only articles and livestreams carry the Bluesky
     post fields. *)
  type atmosphere_explore_item = {
    featured : bool;
    bsky_post_ref : Embed.Embed.strong_ref option;
    view_bsky_post : Yojson.Safe.t option;
    view : Yojson.Safe.t;
  }

  (* getAtmosphereExploreTab#articleList / #publicationList / #galleryList
     / #livestreamList. *)
  type atmosphere_explore_list = {
    items : atmosphere_explore_item list;
    rec_id_str : string option;
  }

  type atmosphere_announcement_banner = {
    id : string option;
    title : string option;
    description : string option;
    url : string option;
    image : string option;
    overlay_color : string option;
    text_color : string option;
  }

  type atmosphere_explore_tab = {
    announcement_banner : atmosphere_announcement_banner option;
    articles : atmosphere_explore_list;
    publications : atmosphere_explore_list;
    photos : atmosphere_explore_list;
    livestreams : atmosphere_explore_list;
    apps : atmosphere_app_card list;
  }

  (* getAtmosphereRecommendedActivity#item. *)
  type atmosphere_recommended_item = {
    view : Yojson.Safe.t;
    feed_context : string option;
  }

  (* Output of getAtmosphereRecommendedActivity and
     getAtmosphereRecommendations. Send interaction feedback for [items] to
     [feed_uri] through the feed generator [feed_did]. *)
  type atmosphere_recommended_activity = {
    items : atmosphere_recommended_item list;
    rec_id_str : string option;
    feed_uri : string option;
    feed_did : string option;
  }

  (* getAtmosphereRecordViews#recordRef (input). Omit [cid] for the
     latest version. *)
  type atmosphere_record_ref = { uri : string; cid : string option }

  (* getAtmosphereRecordView output and getAtmosphereRecordViews#recordView.
     All fields empty for a missing / invisible record. *)
  type atmosphere_record_view = {
    view : Yojson.Safe.t option;
    associated_refs : Embed.Embed.strong_ref list;
    associated_records : Yojson.Safe.t list;
  }

  type atmosphere_record_views = { views : atmosphere_record_view list }

  (* getAtmosphereTimeline (v1) defs. *)
  type atmosphere_activity_record = {
    uri : string;
    cid : string;
    indexed_at : string;
  }

  type atmosphere_viewer_state = { subscribed : bool }

  type atmosphere_activity_group_item = {
    record : atmosphere_activity_record;
    collection : string;
  }

  type atmosphere_activity_related_group = {
    collection : string;
    activities : atmosphere_activity_group_item list;
    actors : Actor.short_profile list;
  }

  type atmosphere_activity_item = {
    record : atmosphere_activity_record;
    collection : string;
    viewer_state : atmosphere_viewer_state;
    related_activity : atmosphere_activity_related_group list;
    bsky_post_ref : Embed.Embed.strong_ref option;
    view_bsky_post : Yojson.Safe.t option;
    view : Yojson.Safe.t option;
  }

  type atmosphere_activity_actor_group = {
    id : string;
    collection : string;
    indexed_at : string;
    actor : string;
    item : atmosphere_activity_item;
    uris : string list;
  }

  type atmosphere_activity_subject = {
    uri : string;
    viewer_state : atmosphere_viewer_state;
    bsky_post_ref : Embed.Embed.strong_ref option;
    view_bsky_post : Yojson.Safe.t option;
    view : Yojson.Safe.t;
  }

  type atmosphere_activity_subject_group = {
    id : string;
    collection : string;
    indexed_at : string;
    subject : atmosphere_activity_subject;
    activities : atmosphere_activity_group_item list;
    actors : Actor.short_profile list;
  }

  type atmosphere_timeline_entry =
    [ `Item of atmosphere_activity_item
    | `Actor_group of atmosphere_activity_actor_group
    | `Subject_group of atmosphere_activity_subject_group
    | `Unknown of Yojson.Safe.t ]
  (** [app.bsky.unspecced.getAtmosphereTimeline] [feed] union. Unknown
      entry types stay [`Unknown]. *)

  type atmosphere_timeline = {
    cursor : string option;
    feed : atmosphere_timeline_entry list;
  }

  (* getAtmosphereTimelineV2 defs. [ref] is the activity record's
     strongRef. *)
  type atmosphere_v2_subject = {
    ref : Embed.Embed.strong_ref;
    view : Yojson.Safe.t;
    bsky_post_ref : Embed.Embed.strong_ref option;
    bsky_post_view : Yojson.Safe.t option;
  }

  type atmosphere_v2_related_activity = {
    ref : Embed.Embed.strong_ref;
    collection : string;
    indexed_at : string;
    actor : string;
  }

  type atmosphere_v2_item = {
    ref : Embed.Embed.strong_ref;
    collection : string;
    indexed_at : string;
    actor : string;
    subject : atmosphere_v2_subject;
    related_activity : atmosphere_v2_related_activity list;
  }

  type atmosphere_v2_actor_group_item = {
    ref : Embed.Embed.strong_ref;
    indexed_at : string;
    subject : string;
  }

  type atmosphere_v2_actor_group = {
    collection : string;
    indexed_at : string;
    actor : string;
    subjects : atmosphere_v2_subject list;
    activities : atmosphere_v2_actor_group_item list;
  }

  type atmosphere_v2_subject_group_item = {
    ref : Embed.Embed.strong_ref;
    indexed_at : string;
    actor : string;
  }

  type atmosphere_v2_subject_group = {
    collection : string;
    indexed_at : string;
    subject : atmosphere_v2_subject;
    activities : atmosphere_v2_subject_group_item list;
  }

  type atmosphere_timeline_v2_entry =
    [ `Item of atmosphere_v2_item
    | `Actor_group of atmosphere_v2_actor_group
    | `Subject_group of atmosphere_v2_subject_group
    | `Unknown of Yojson.Safe.t ]
  (** [app.bsky.unspecced.getAtmosphereTimelineV2] [feed] union. Unknown
      entry types stay [`Unknown]. *)

  type atmosphere_timeline_v2 = {
    cursor : string option;
    feed : atmosphere_timeline_v2_entry list;
    related_views : Actor.short_profile list;
  }

  let assoc_member json field =
    match Yojson.Safe.Util.member field json with
    | `Assoc _ as v -> Some v
    | _ -> None

  let assoc_list json field =
    List.filter
      (function `Assoc _ -> true | _ -> false)
      (Client.list_member json field)

  let strong_ref_member json field : Embed.Embed.strong_ref =
    Embed.Embed.parse_strong_ref
      (match assoc_member json field with Some r -> r | None -> `Assoc [])

  let strong_ref_opt json field : Embed.Embed.strong_ref option =
    Option.map Embed.Embed.parse_strong_ref (assoc_member json field)

  let view_member json : Yojson.Safe.t =
    match assoc_member json "view" with Some v -> v | None -> `Null

  (* profileViewBasic list entries: skip anything without a [did] (or an
     unrecognised [$type] in a union) instead of raising. *)
  let parse_profile_basic_list json field : Actor.short_profile list =
    List.filter_map
      (fun p ->
        let ty = Client.string_opt p "$type" |> Option.value ~default:"" in
        match Yojson.Safe.Util.member "did" p with
        | `String _ when ty = "" || ends_with "#profileViewBasic" ty ->
            Some (Actor.parse_short_profile p)
        | _ -> None)
      (assoc_list json field)

  let parse_atmosphere_skeleton_item json : atmosphere_skeleton_item =
    {
      uri = Client.string_member json "uri";
      feed_context = Client.string_opt json "feedContext";
    }

  (** Parse an Atmosphere recommendation skeleton whose item array is
      [field]: [items] for
      [app.bsky.unspecced.getAtmosphereActivityRecommendations],
      [articles] for
      [app.bsky.unspecced.getAtmosphereExploreArticleRecommendations],
      [galleries] for
      [app.bsky.unspecced.getAtmosphereExploreGalleryRecommendations],
      [publications] for
      [app.bsky.unspecced.getAtmosphereExplorePublicationRecommendations]. *)
  let parse_atmosphere_skeleton ?(field = "items") json : atmosphere_skeleton =
    {
      items = List.map parse_atmosphere_skeleton_item (assoc_list json field);
      rec_id_str = Client.string_opt json "recIdStr";
    }

  let parse_atmosphere_app_card json : atmosphere_app_card =
    {
      id = Client.string_opt json "id";
      title = Client.string_opt json "title";
      description = Client.string_opt json "description";
      logo = Client.string_opt json "logo";
      banner = Client.string_opt json "banner";
      background_image = Client.string_opt json "backgroundImage";
      overlay_color = Client.string_opt json "overlayColor";
      text_color = Client.string_opt json "textColor";
      url = Client.string_opt json "url";
      category = Client.string_opt json "category";
      profile =
        (match assoc_member json "profile" with
        | Some p -> (
            match Yojson.Safe.Util.member "did" p with
            | `String _ -> Some (Actor.parse_profile p)
            | _ -> None)
        | None -> None);
    }

  (** Parse [app.bsky.unspecced.getAtmosphereApps] output. *)
  let parse_atmosphere_apps json : atmosphere_apps =
    { apps = List.map parse_atmosphere_app_card (assoc_list json "apps") }

  let parse_atmosphere_explore_item json : atmosphere_explore_item =
    {
      featured = Client.bool_member json "featured";
      bsky_post_ref = strong_ref_opt json "bskyPostRef";
      view_bsky_post = assoc_member json "viewBskyPost";
      view = view_member json;
    }

  let parse_atmosphere_explore_list json : atmosphere_explore_list =
    {
      items = List.map parse_atmosphere_explore_item (assoc_list json "items");
      rec_id_str = Client.string_opt json "recIdStr";
    }

  let parse_atmosphere_announcement_banner json : atmosphere_announcement_banner
      =
    {
      id = Client.string_opt json "id";
      title = Client.string_opt json "title";
      description = Client.string_opt json "description";
      url = Client.string_opt json "url";
      image = Client.string_opt json "image";
      overlay_color = Client.string_opt json "overlayColor";
      text_color = Client.string_opt json "textColor";
    }

  (** Parse [app.bsky.unspecced.getAtmosphereExploreTab] output. Missing
      lists parse as empty. *)
  let parse_atmosphere_explore_tab json : atmosphere_explore_tab =
    let list field : atmosphere_explore_list =
      parse_atmosphere_explore_list
        (match assoc_member json field with Some l -> l | None -> `Assoc [])
    in
    {
      announcement_banner =
        Option.map parse_atmosphere_announcement_banner
          (assoc_member json "announcementBanner");
      articles = list "articles";
      publications = list "publications";
      photos = list "photos";
      livestreams = list "livestreams";
      apps = List.map parse_atmosphere_app_card (assoc_list json "apps");
    }

  let parse_atmosphere_recommended_item json : atmosphere_recommended_item =
    {
      view = view_member json;
      feed_context = Client.string_opt json "feedContext";
    }

  (** Parse [app.bsky.unspecced.getAtmosphereRecommendedActivity] or
      [app.bsky.unspecced.getAtmosphereRecommendations] output. *)
  let parse_atmosphere_recommended_activity json :
      atmosphere_recommended_activity =
    {
      items =
        List.map parse_atmosphere_recommended_item (assoc_list json "items");
      rec_id_str = Client.string_opt json "recIdStr";
      feed_uri = Client.string_opt json "feedUri";
      feed_did = Client.string_opt json "feedDid";
    }

  (** Parse [app.bsky.unspecced.getAtmosphereRecordView] output (also one
      [app.bsky.unspecced.getAtmosphereRecordViews#recordView]). *)
  let parse_atmosphere_record_view json : atmosphere_record_view =
    {
      view = assoc_member json "view";
      associated_refs =
        List.map Embed.Embed.parse_strong_ref (assoc_list json "associatedRefs");
      associated_records = Client.list_member json "associatedRecords";
    }

  (** Parse [app.bsky.unspecced.getAtmosphereRecordViews] output.
      Non-object entries still parse (as an empty view) so results stay
      index-aligned with the request. *)
  let parse_atmosphere_record_views json : atmosphere_record_views =
    {
      views =
        List.map
          (function
            | `Assoc _ as v -> parse_atmosphere_record_view v
            | _ -> parse_atmosphere_record_view (`Assoc []))
          (Client.list_member json "views");
    }

  let parse_atmosphere_activity_record json : atmosphere_activity_record =
    {
      uri = Client.string_member json "uri";
      cid = Client.string_member json "cid";
      indexed_at = Client.string_member json "indexedAt";
    }

  let record_member json : atmosphere_activity_record =
    match assoc_member json "record" with
    | Some r -> parse_atmosphere_activity_record r
    | None -> { uri = ""; cid = ""; indexed_at = "" }

  let viewer_state_member json : atmosphere_viewer_state =
    match assoc_member json "viewerState" with
    | Some v -> { subscribed = Client.bool_member v "subscribed" }
    | None -> { subscribed = false }

  let parse_atmosphere_activity_group_item json : atmosphere_activity_group_item
      =
    {
      record = record_member json;
      collection = Client.string_member json "collection";
    }

  let parse_atmosphere_activity_related_group json :
      atmosphere_activity_related_group =
    {
      collection = Client.string_member json "collection";
      activities =
        List.map parse_atmosphere_activity_group_item
          (assoc_list json "activities");
      actors = parse_profile_basic_list json "actors";
    }

  let parse_atmosphere_activity_item json : atmosphere_activity_item =
    {
      record = record_member json;
      collection = Client.string_member json "collection";
      viewer_state = viewer_state_member json;
      related_activity =
        List.map parse_atmosphere_activity_related_group
          (assoc_list json "relatedActivity");
      bsky_post_ref = strong_ref_opt json "bskyPostRef";
      view_bsky_post = assoc_member json "viewBskyPost";
      view = assoc_member json "view";
    }

  let parse_atmosphere_activity_actor_group json :
      atmosphere_activity_actor_group =
    {
      id = Client.string_member json "id";
      collection = Client.string_member json "collection";
      indexed_at = Client.string_member json "indexedAt";
      actor = Client.string_member json "actor";
      item =
        parse_atmosphere_activity_item
          (match assoc_member json "item" with
          | Some i -> i
          | None -> `Assoc []);
      uris = string_list json "uris";
    }

  let parse_atmosphere_activity_subject json : atmosphere_activity_subject =
    {
      uri = Client.string_member json "uri";
      viewer_state = viewer_state_member json;
      bsky_post_ref = strong_ref_opt json "bskyPostRef";
      view_bsky_post = assoc_member json "viewBskyPost";
      view = view_member json;
    }

  let parse_atmosphere_activity_subject_group json :
      atmosphere_activity_subject_group =
    {
      id = Client.string_member json "id";
      collection = Client.string_member json "collection";
      indexed_at = Client.string_member json "indexedAt";
      subject =
        parse_atmosphere_activity_subject
          (match assoc_member json "subject" with
          | Some s -> s
          | None -> `Assoc []);
      activities =
        List.map parse_atmosphere_activity_group_item
          (assoc_list json "activities");
      actors = parse_profile_basic_list json "actors";
    }

  (** Parse one [getAtmosphereTimeline] [feed] entry by its [$type]
      suffix. *)
  let parse_atmosphere_timeline_entry json : atmosphere_timeline_entry =
    let ty = Client.string_opt json "$type" |> Option.value ~default:"" in
    if ends_with "#activityItem" ty then
      `Item (parse_atmosphere_activity_item json)
    else if ends_with "#activityActorGroup" ty then
      `Actor_group (parse_atmosphere_activity_actor_group json)
    else if ends_with "#activitySubjectGroup" ty then
      `Subject_group (parse_atmosphere_activity_subject_group json)
    else `Unknown json

  (** Parse [app.bsky.unspecced.getAtmosphereTimeline] output. *)
  let parse_atmosphere_timeline json : atmosphere_timeline =
    {
      cursor = Client.string_opt json "cursor";
      feed = List.map parse_atmosphere_timeline_entry (assoc_list json "feed");
    }

  let parse_atmosphere_v2_subject json : atmosphere_v2_subject =
    {
      ref = strong_ref_member json "ref";
      view = view_member json;
      bsky_post_ref = strong_ref_opt json "bskyPostRef";
      bsky_post_view = assoc_member json "bskyPostView";
    }

  let subject_v2_member json : atmosphere_v2_subject =
    parse_atmosphere_v2_subject
      (match assoc_member json "subject" with Some s -> s | None -> `Assoc [])

  let parse_atmosphere_v2_related_activity json : atmosphere_v2_related_activity
      =
    {
      ref = strong_ref_member json "ref";
      collection = Client.string_member json "collection";
      indexed_at = Client.string_member json "indexedAt";
      actor = Client.string_member json "actor";
    }

  let parse_atmosphere_v2_item json : atmosphere_v2_item =
    {
      ref = strong_ref_member json "ref";
      collection = Client.string_member json "collection";
      indexed_at = Client.string_member json "indexedAt";
      actor = Client.string_member json "actor";
      subject = subject_v2_member json;
      related_activity =
        List.map parse_atmosphere_v2_related_activity
          (assoc_list json "relatedActivity");
    }

  let parse_atmosphere_v2_actor_group_item json : atmosphere_v2_actor_group_item
      =
    {
      ref = strong_ref_member json "ref";
      indexed_at = Client.string_member json "indexedAt";
      subject = Client.string_member json "subject";
    }

  let parse_atmosphere_v2_actor_group json : atmosphere_v2_actor_group =
    {
      collection = Client.string_member json "collection";
      indexed_at = Client.string_member json "indexedAt";
      actor = Client.string_member json "actor";
      subjects =
        List.map parse_atmosphere_v2_subject (assoc_list json "subjects");
      activities =
        List.map parse_atmosphere_v2_actor_group_item
          (assoc_list json "activities");
    }

  let parse_atmosphere_v2_subject_group_item json :
      atmosphere_v2_subject_group_item =
    {
      ref = strong_ref_member json "ref";
      indexed_at = Client.string_member json "indexedAt";
      actor = Client.string_member json "actor";
    }

  let parse_atmosphere_v2_subject_group json : atmosphere_v2_subject_group =
    {
      collection = Client.string_member json "collection";
      indexed_at = Client.string_member json "indexedAt";
      subject = subject_v2_member json;
      activities =
        List.map parse_atmosphere_v2_subject_group_item
          (assoc_list json "activities");
    }

  (** Parse one [getAtmosphereTimelineV2] [feed] entry by its [$type]
      suffix. *)
  let parse_atmosphere_timeline_v2_entry json : atmosphere_timeline_v2_entry =
    let ty = Client.string_opt json "$type" |> Option.value ~default:"" in
    if ends_with "#activityItem" ty then `Item (parse_atmosphere_v2_item json)
    else if ends_with "#activityActorGroup" ty then
      `Actor_group (parse_atmosphere_v2_actor_group json)
    else if ends_with "#activitySubjectGroup" ty then
      `Subject_group (parse_atmosphere_v2_subject_group json)
    else `Unknown json

  (** Parse [app.bsky.unspecced.getAtmosphereTimelineV2] output. Related
      views that are not [profileViewBasic] are dropped. *)
  let parse_atmosphere_timeline_v2 json : atmosphere_timeline_v2 =
    {
      cursor = Client.string_opt json "cursor";
      feed =
        List.map parse_atmosphere_timeline_v2_entry (assoc_list json "feed");
      related_views = parse_profile_basic_list json "relatedViews";
    }

  (** Query-string pairs shared by the Atmosphere recommendation
      skeletons ([app.bsky.unspecced.getAtmosphereActivityRecommendations],
      [app.bsky.unspecced.getAtmosphereExploreArticleRecommendations],
      [app.bsky.unspecced.getAtmosphereExploreGalleryRecommendations],
      [app.bsky.unspecced.getAtmosphereExplorePublicationRecommendations]).
      Currently sent fields only: optional [viewer] / [limit]. For
      [getAtmosphereRecommendations] itself, see
      [get_atmosphere_recommendations_of_kind_body]. *)
  let get_atmosphere_recommendations_body ?viewer ?limit () :
      (string * string) list =
    Client.opt_pair "viewer" viewer @ Client.opt_int "limit" limit

  (** Query-string pairs for [app.bsky.unspecced.getAtmosphereApps].
      Currently sent fields only: optional [category]. *)
  let get_atmosphere_apps_body ?category () : (string * string) list =
    Client.opt_pair "category" category

  (** Query-string pairs for [app.bsky.unspecced.getAtmosphereExploreTab].
      Currently sent fields only: repeated [langs]. *)
  let get_atmosphere_explore_tab_body ?(langs = []) () : (string * string) list
      =
    Client.repeat_param "langs" langs

  (** Query-string pairs for
      [app.bsky.unspecced.getAtmosphereRecommendedActivity]. Currently
      sent fields only: optional [limit], repeated [langs]. *)
  let get_atmosphere_recommended_activity_body ?limit ?(langs = []) () :
      (string * string) list =
    Client.opt_int "limit" limit @ Client.repeat_param "langs" langs

  (** Query-string pairs for
      [app.bsky.unspecced.getAtmosphereRecommendations]: required [kind],
      optional [limit], repeated [langs]. *)
  let get_atmosphere_recommendations_of_kind_body ~kind ?limit ?(langs = []) ()
      : (string * string) list =
    ("kind", kind)
    :: get_atmosphere_recommended_activity_body ?limit ~langs ()

  (** Query-string pairs for [app.bsky.unspecced.getAtmosphereRecordView].
      Required [uri], optional [cid] (pins the exact record version). *)
  let get_atmosphere_record_view_body ~uri ?cid () : (string * string) list =
    ("uri", uri) :: Client.opt_pair "cid" cid

  (** JSON body for [app.bsky.unspecced.getAtmosphereRecordViews]
      ([records], 1-25 refs; [cid] omitted means latest). *)
  let get_atmosphere_record_views_body ~(records : atmosphere_record_ref list) :
      Yojson.Safe.t =
    `Assoc
      [
        ( "records",
          `List
            (List.map
               (fun (r : atmosphere_record_ref) ->
                 `Assoc
                   (("uri", `String r.uri)
                   ::
                   (match r.cid with
                   | Some c -> [ ("cid", `String c) ]
                   | None -> [])))
               records) );
      ]

  (** Query-string pairs for [app.bsky.unspecced.getAtmosphereTimelineV2]
      (and the removed v1 [getAtmosphereTimeline]). Currently sent fields
      only: optional [cursor]. *)
  let get_atmosphere_timeline_body ?cursor () : (string * string) list =
    Client.opt_pair "cursor" cursor

  (** Recommended Standard.site article / Grain gallery skeleton via
      [app.bsky.unspecced.getAtmosphereActivityRecommendations]. Optional
      [viewer] / [limit] map to the lexicon query. Intended to be
      hydrated by [get_atmosphere_recommended_activity]. *)
  let get_atmosphere_activity_recommendations ?session ?host ?viewer ?limit () :
      atmosphere_skeleton =
    Client.get_json ?session ?host
      "app.bsky.unspecced.getAtmosphereActivityRecommendations"
      (get_atmosphere_recommendations_body ?viewer ?limit ())
    |> parse_atmosphere_skeleton ~field:"items"

  (** Curated Atmosphere apps via [app.bsky.unspecced.getAtmosphereApps].
      Optional [category] maps to the lexicon query: ["featured"] returns
      up to 10 featured apps in curated order, any other value matches an
      app card's category exactly, and omitting it returns all apps.
      Works without a session; with one, app profiles include viewer
      state. *)
  let get_atmosphere_apps ?session ?host ?category () : atmosphere_apps =
    Client.get_json ?session ?host "app.bsky.unspecced.getAtmosphereApps"
      (get_atmosphere_apps_body ?category ())
    |> parse_atmosphere_apps

  (** Recommended Atmosphere Explore article skeleton via
      [app.bsky.unspecced.getAtmosphereExploreArticleRecommendations].
      Optional [viewer] / [limit] map to the lexicon query. Items come
      from [articles]. *)
  let get_atmosphere_explore_article_recommendations ?session ?host ?viewer
      ?limit () : atmosphere_skeleton =
    Client.get_json ?session ?host
      "app.bsky.unspecced.getAtmosphereExploreArticleRecommendations"
      (get_atmosphere_recommendations_body ?viewer ?limit ())
    |> parse_atmosphere_skeleton ~field:"articles"

  (** Recommended Atmosphere Explore Grain gallery skeleton via
      [app.bsky.unspecced.getAtmosphereExploreGalleryRecommendations].
      Optional [viewer] / [limit] map to the lexicon query. Items come
      from [galleries]. *)
  let get_atmosphere_explore_gallery_recommendations ?session ?host ?viewer
      ?limit () : atmosphere_skeleton =
    Client.get_json ?session ?host
      "app.bsky.unspecced.getAtmosphereExploreGalleryRecommendations"
      (get_atmosphere_recommendations_body ?viewer ?limit ())
    |> parse_atmosphere_skeleton ~field:"galleries"

  (** Recommended Standard.site publication skeleton via
      [app.bsky.unspecced.getAtmosphereExplorePublicationRecommendations].
      Optional [viewer] / [limit] map to the lexicon query. Items come
      from [publications]. *)
  let get_atmosphere_explore_publication_recommendations ?session ?host ?viewer
      ?limit () : atmosphere_skeleton =
    Client.get_json ?session ?host
      "app.bsky.unspecced.getAtmosphereExplorePublicationRecommendations"
      (get_atmosphere_recommendations_body ?viewer ?limit ())
    |> parse_atmosphere_skeleton ~field:"publications"

  (** Atmosphere Explore tab (articles, publications, photos,
      livestreams, apps) via [app.bsky.unspecced.getAtmosphereExploreTab].
      Optional [langs] maps to the lexicon query. Works without a
      session. *)
  let get_atmosphere_explore_tab ?session ?host ?langs () :
      atmosphere_explore_tab =
    Client.get_json ?session ?host "app.bsky.unspecced.getAtmosphereExploreTab"
      (get_atmosphere_explore_tab_body ?langs ())
    |> parse_atmosphere_explore_tab

  (** Hydrated Atmosphere activity recommendations via
      [app.bsky.unspecced.getAtmosphereRecommendedActivity]. Optional
      [limit] / [langs] map to the lexicon query. Works without a
      session. *)
  let get_atmosphere_recommended_activity ?session ?host ?limit ?langs () :
      atmosphere_recommended_activity =
    Client.get_json ?session ?host
      "app.bsky.unspecced.getAtmosphereRecommendedActivity"
      (get_atmosphere_recommended_activity_body ?limit ?langs ())
    |> parse_atmosphere_recommended_activity

  (** Hydrated Atmosphere recommendations of one [kind] (["articles"],
      ["publications"], or ["galleries"]; the server rejects others) via
      [app.bsky.unspecced.getAtmosphereRecommendations]. Optional [limit]
      / [langs] map to the lexicon query. Works without a session. *)
  let get_atmosphere_recommendations ?session ?host ~kind ?limit ?langs () :
      atmosphere_recommended_activity =
    Client.get_json ?session ?host
      "app.bsky.unspecced.getAtmosphereRecommendations"
      (get_atmosphere_recommendations_of_kind_body ~kind ?limit ?langs ())
    |> parse_atmosphere_recommended_activity

  (** Hydrated view of one Atmosphere record via
      [app.bsky.unspecced.getAtmosphereRecordView] (session required).
      Optional [cid] pins the exact version. Missing or invisible
      records return an empty view. *)
  let get_atmosphere_record_view (s : Session.session) ~uri ?cid () :
      atmosphere_record_view =
    Client.get_json ~session:s "app.bsky.unspecced.getAtmosphereRecordView"
      (get_atmosphere_record_view_body ~uri ?cid ())
    |> parse_atmosphere_record_view

  (** Hydrated views for up to 25 Atmosphere records via the
      [app.bsky.unspecced.getAtmosphereRecordViews] procedure (session
      required). Results are index-aligned with [records]. *)
  let get_atmosphere_record_views (s : Session.session) ~records () :
      atmosphere_record_views =
    Client.post_json ~session:s "app.bsky.unspecced.getAtmosphereRecordViews"
      (Yojson.Safe.to_string (get_atmosphere_record_views_body ~records))
    |> parse_atmosphere_record_views

  (** The session's Atmosphere activity timeline via
      [app.bsky.unspecced.getAtmosphereTimeline] (session required).
      Optional [cursor] maps to the lexicon query.

      @deprecated Upstream removed this lexicon as unused
      (bluesky-social/bsky#125). Use [get_atmosphere_timeline_v2]. *)
  let get_atmosphere_timeline (s : Session.session) ?cursor () :
      atmosphere_timeline =
    Client.get_json ~session:s "app.bsky.unspecced.getAtmosphereTimeline"
      (get_atmosphere_timeline_body ?cursor ())
    |> parse_atmosphere_timeline

  (** The session's pre-grouped Atmosphere activity timeline via
      [app.bsky.unspecced.getAtmosphereTimelineV2] (session required).
      Optional [cursor] maps to the lexicon query. *)
  let get_atmosphere_timeline_v2 (s : Session.session) ?cursor () :
      atmosphere_timeline_v2 =
    Client.get_json ~session:s "app.bsky.unspecced.getAtmosphereTimelineV2"
      (get_atmosphere_timeline_body ?cursor ())
    |> parse_atmosphere_timeline_v2
end
