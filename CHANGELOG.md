# Changelog

All notable changes to this project are documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/).
Current package version is **2.2.1** (`dune-project` / `atproto.opam`),
tagged [`2.2.1`](https://github.com/david-engelmann/atproto/releases/tag/2.2.1).
On opam, 2.2.1 follows **2.1.0** and **1.0.2**. **2.0.0** and **2.2.0**
were tagged but never published there; 2.1.0 and 2.2.1 contain them.

This file is the human-readable release history. PR numbers are
included sparingly so a change can be traced; they are not a
substitute for `git log`.

## [Unreleased]

## [2.2.1] - 2026-12-22

Fixes found by running the library against two PDS implementations, the
official one and [diamondback](https://github.com/haileyok/diamondback),
and against diamondback's Spaces test vectors.

### Security

- `wss://` streams (firehose, Jetstream, labels) and the HTTP/2 client
  (`Http_client`, `Client.get_json_h2`, `Client.post_json_h2`) check the
  server's TLS certificate. They accepted any, and `~tls_verify:true` did
  nothing, so someone on the network path could pose as the server and
  read an access token sent with the `_h2` functions. Other XRPC and OAuth
  requests go through Cohttp, which checks. A refused certificate raises
  `Tls_client.Certificate_error`. For a private certificate authority set
  `SSL_CERT_FILE`, or pass `~tls_verify:false` to `Websocket.connect`.

### Fixed

- OAuth requests to a PDS recover when the DPoP nonce goes stale. A PDS
  answers 401 with a new nonce, and the retry only looked for 400, so the
  call failed.
- `Repo.create_record`, `put_record`, `apply_writes` and their variants
  can write records of your own lexicons. They always sent
  `validate: true`, which a PDS refuses for a lexicon it doesn't know.
  Now the server checks the lexicons it knows and accepts the rest; pass
  `~validate:true` for the old behavior.
- The firehose, Jetstream and label streams keep going when a signal
  arrives while they wait. One that a program handles, such as `SIGCHLD`
  under Lwt, used to end the stream with an SSL read error.
- Closing a `wss://` connection closes its socket. Each reconnect used to
  leave one open.
- `Http_client` tries a host's other addresses when the first can't be
  reached.
- `Repo_sync.is_preorder` is right for a repo with two equal records. Their
  block comes once in the archive, and it counted that as out of order.
- `Dag_cbor` refuses text that isn't valid UTF-8 and tags other than 42.
- `Did_key` no longer accepts a key that starts with a capital `Z`.
- Structured fields refuse misplaced base64 padding.
- Spaces (experimental): tokens that give the same name twice and key
  shares not in compressed form are refused. Client attestations get the
  checks upstream makes: `crit`, `nbf`, the type of `iat`, and expiry
  without clock skew.

### Changed

- The tests pass where a local server can't run: on Windows, and in
  opam's macOS sandbox.
- The package isn't offered on Cygwin, where `zstd` doesn't build.

## [2.2.0] - 2026-12-22

The package now installs on macOS and on OCaml 5.4 and later, with fewer
dependencies. `getBlob` and the video upload limits work against Bluesky's
servers, and the bindings match Bluesky's current lexicons. Two examples
run offline, with no account.

**Upgrading from 2.1.0:** existing function calls still compile. Some
records gained fields, listed under Changed, so code that builds those
records with `{ ... }` literals needs an edit. Lexicons gain fields often,
so a minor release may add record fields. A change that breaks function
calls waits for a major release.

### Added

- Two offline examples whose output the tests check.
  `examples/hello.ml` detects links and hashtags, builds a post, and
  computes its CID. `examples/spaces_client.ml` is now a walkthrough of
  the experimental Spaces client: a verified read, a refused forgery, and
  a sync, all against canned replies.
- `Cohttp_client.timeout` (or `ATP_HTTP_TIMEOUT`): a limit in seconds for
  XRPC requests, which could wait forever on a stalled server. Off by
  default; past it, the call raises `Cohttp_client.Timeout`.
- Post topics: `Records.post ?topic`, `Feed.search_topics` (suggestions
  for a prefix, `app.bsky.feed.searchTopics`), `?topics` on
  `Feed.search_posts_v2`, and `topic` on parsed posts and drafts.
- `Unspecced.get_atmosphere_recommendations` (articles, publications, or
  galleries) and
  `Unspecced.get_atmosphere_explore_publication_recommendations`.
- `Unspecced.get_suggested_starter_packs_page` and
  `get_onboarding_suggested_starter_packs_page`: the same starter packs
  with the `rec_id_str` that recommendation events need.
- `Draft.make_draft_post`: builds a draft post without a record literal.

### Changed

- Lexicon pin: bluesky-social/bsky `cfaf2d9b` → `c9ff1a86` (432 NSIDs),
  every one bound or explicitly skipped. Upstream removed
  `app.bsky.unspecced.getAtmosphereTimeline` and gave
  `getAtmosphereApps` a `featured` category.
- New record fields for new lexicon fields. Old responses still parse.
  Code that builds these records with `{ ... }` literals must add the
  field: `topic` on `Feed.post_record`, `Feed.post_view`,
  `Repo.post_record`, and `Draft.draft_post` (or use
  `Draft.make_draft_post`); `banner` on `Actor.short_profile` and
  `short_profile_without_description`; `validation_errors` on
  `Embed.embed_external_view`; `rec_id_str` on
  `Unspecced.suggested_feeds` and `uri_skeleton`; `feed_uri` and
  `feed_did` on `Unspecced.atmosphere_recommended_activity`.
- The bundled `app.bsky.authFullApp` and `app.bsky.authViewAll`
  permission sets grant `app.bsky.feed.searchTopics`, as upstream.
- Upstream lexicon drift no longer turns CI red: the `lexicon-pin`
  workflow tracks it in an issue. It now diffs the lexicon trees, so it
  cannot miss changes when upstream is more than 300 files ahead.

- Fewer dependencies: `core`, `async`, `ppx_jane`, `cohttp-async`,
  `httpaf`, and `httpaf-lwt-unix` are gone. Nothing used them. A project
  that relied on `atproto` to install them must now list them itself.

### Deprecated

- `Contact.send_notification`, `Contact.send_notification_service`, and
  `Chat.subscribe_mod_events`: upstream moved both endpoints to its
  internal namespace.
- `Unspecced.get_atmosphere_timeline` (marked `@deprecated` in its
  docs): its endpoint was removed upstream (bluesky-social/bsky#125).
  Use `get_atmosphere_timeline_v2`.

### Fixed

- The package installs on OCaml 5.4 and later. Only an unused dependency
  kept it below 5.4.
- The package installs on macOS. `zstandard`, which is Linux-only on
  opam, is replaced by [`zstd`](https://opam.ocaml.org/packages/zstd/),
  a binding to the same libzstd. CI now builds and tests on macOS. The
  `Jetstream` API is unchanged. `lwt` 5.10.2, 5.10.3, 6.1.3, and
  6.1.4 are excluded: they crash on macOS during network calls
  (ocsigen/lwt#1172).
- `Video.get_upload_limits` was refused with HTTP 401: it sent the upload
  token, whose audience is the PDS. It now mints a token for the video
  service (`Video.mint_upload_limits_token`, `Video.service_did`).
- `Label.query_labels` takes `?sources`, which Bluesky's AppView requires.
- `Sync.get_blob` and `Sync.download_image` work with Bluesky's servers,
  which answer with a redirect to blob storage. The redirect text used to
  be returned as the blob. XRPC GETs follow up to five redirects, and drop
  the session token when one leaves the host.
- `Sync.download_image` raises on an HTTP error. It used to return without
  writing a file. It also makes one request instead of two.
- CI fails when a test fails. The test and lexicon coverage steps were
  piped into `tee`, which hid their exit codes. The required job no longer
  uses a real account; those tests run in the PublicLive workflow.

## [2.1.0] - 2026-12-10

Guides and helpers so the documentation works as written: a Spaces
guide with a live tour, a Cookbook for everyday tasks, `Facet.detect`,
image-embed helpers, and `Session.create_session ?host`. HTTP errors
outside `Client` now raise. Everything in 2.0.0 is included; 2.0.0
itself is not published to opam, so on opam this release follows
1.0.2 (see 2.0.0 below for its breaking changes).

### Added

- Spaces guide (`doc/spaces.mld`, on the
  [odoc site](https://david-engelmann.github.io/atproto/atproto/spaces.html)):
  terms, a step-by-step walk through `Space_xrpc`, errors, and how the
  client is tested.
- `examples/spaces_tour.ml`: a space end to end (create, add a member
  on another PDS, write, MAC-verified read, writer set, incremental
  sync, refusal, delete) against the official PDS as space host. CI's
  `local-spaces` job runs it.
- `Session.create_session ?host`: log in to a given PDS instead of
  `ATP_HOST`.
- Cookbook (`doc/cookbook.mld`, on the
  [odoc site](https://david-engelmann.github.io/atproto/atproto/cookbook.html))
  and `examples/cookbook.ml`: sign in, post with links, hashtags, and
  mentions, reply, like, follow, post an image, read a feed, handle an
  error, delete, and tail Jetstream. CI's `local-pds` job runs it.
- `Facet.detect`: find links, hashtags, and mentions in post text, as
  facets with UTF-8 byte offsets, so they are clickable. Mentions take
  a handle resolver.
- `Embed.images` and `Embed.image_of_blob`: an image embed from
  `Repo.upload_blob`'s result.

### Changed

- `atproto.opam` declares `x-maintenance-intent: ["(latest)"]`: only
  the latest release gets fixes, as `SECURITY.md` says (opam-repository
  archiving policy).
- `Auth.origin_of_host` returns a host that already has an `http://` or
  `https://` scheme as given, so `~host:"http://localhost:2583"` works
  without `ATP_SCHEME`.

### Fixed

- `Session.create_session` (and `Auth.make_auth_token_request`) raise
  `Error.Xrpc_error` when the host refuses the login, for example
  `(401, { error = "AuthenticationRequired"; _ })`, instead of a JSON
  decoding error.
- The HTTP calls that did not go through `Client` now raise
  `Error.Xrpc_error` on HTTP status 400 or above too:
  `Repo.upload_blob`, `Repo.import_repo`, `Sync.get_repo` and the other
  raw `com.atproto.sync` byte reads, `Sync.get_blob`,
  `Sync.get_blocks_bytes`, `Video.upload_video`, `Video.upload_part`,
  and `Auth.refresh_auth_token_request`. Before, an error body was
  parsed as a result or returned as data. `Video.upload_video` still
  returns a job status when the error body names a job, as the video
  service's `already_exists` does.
- `Identity.plc_directory` treats an `ATP_HOST` or `~host` given as an
  origin (`http://localhost:2583`, `http://[::1]:2583`) as local, and
  uses the local PLC directory.
- `Facet.detect` matches the Bluesky app on three edge cases: a link
  must start with a lowercase `http` (`HTTP://` is not linked), an `_`
  right after a handle's characters means no mention even after a
  trailing `.`, and the 64-character hashtag limit counts UTF-16 code
  units, so an emoji counts 2.

## [2.0.0] - 2026-12-09

Spaces, current lexicons, and typed errors. **Breaking**: XRPC errors
raise `Error.Xrpc_error`, response records gained `option` fields for
new lexicon fields, and the experimental spaces modules track the
protocol as merged in
[atproto#6031](https://github.com/bluesky-social/atproto/pull/6031).

- Spaces (permissioned data) as merged upstream, checked against
  upstream's vectors and run against the official PDS as space host.
- Every NSID in the current official lexicons (atproto `ba4721bc`,
  bsky `cfaf2d9b`, 430 NSIDs) has a binding or an explicit skip.
- MST nodes now hash like the reference implementation, so firehose
  commits verify on the live network.
- **Security**: secp256k1 signatures used non-cryptographic nonces in
  1.0.2 and earlier. Rotate affected keys; see
  [SECURITY.md](.github/SECURITY.md).
- Tested against the live network (`ATP_PUBLIC=1`) and the official
  TestNetwork (`@atproto/dev-env` 0.8.6).

### Changed

- **Official lexicons are current again, from both upstream repos.**
  Upstream moved `app.bsky.*`, `chat.bsky.*`, and `network.bsky.*` to
  bluesky-social/bsky; bluesky-social/atproto now holds `com.atproto.*`
  and `tools.ozone.*`. `lexicons/official-nsids.json` pins both
  (atproto `ba4721bc`, bsky `cfaf2d9b`; was atproto `f0d4877a`, about
  440 commits back), `scripts/gen-official-nsids.py` takes one SHA per
  repo, and `@lexicon-coverage` plus the `lexicon-pin` drift job check
  both. 430 NSIDs (was 360), including the spaces NSIDs, so
  `lexicons/space-nsids.json` is gone. Every new NSID is bound; the
  only new skips are Jetstream's `importTimestamps` / `getImportStatus`
  (published, but removed from the server).
- **Breaking: new record fields.** Response records gained `option`
  fields for the new lexicon fields (old responses still parse), so
  code that builds them with `{ ... }` literals must add the fields:
  `Feed.post`, `post_view`, `post_feed`, `reply_feed`, `repost_feed`,
  `timeline`, `interaction` (prefer `Feed.make_interaction`);
  `Embed.ext_view_embed`, `view_record`, `embed_external_view`;
  `Actor.profile`, `bsky_app_state_pref`; `Ozone.report_event`,
  `queue_stats`, `queue_view`, `report_stats`, `report_view`,
  `url_rule`, `safelink_event`; `Jetstream.commit`, `identity`,
  `account`, `sync`. `Ozone`'s `` `Reverse_takedown `` now carries
  `reverse_takedown_event` (with `strike_expires_at`), and
  `report_activity` gains `` `Unassignment ``.
- **Breaking: XRPC errors raise `Error.Xrpc_error`.** The `Client`
  helpers under every typed wrapper (`Feed`, `Actor`, `Graph`, `Chat`,
  `Ozone`, `Server`, ...) ignored the HTTP status, so an error body
  was parsed as an empty result: an expired token gave an empty
  timeline and a method the host does not serve gave a record of empty
  strings. HTTP status 400 or above now raises
  `Error.Xrpc_error (status, { error; message })`, with `error` and
  `message` from the XRPC error body (or the status name, as in the
  official client, when the body is not one). `Error.to_json`,
  `of_response`, and `check_response` are new. `Identity`'s
  resolve-then-directory fallback and `Session.refresh_session` now
  see the typed error too.
- **Breaking: `Jetstream.plan_backfill_url` / `try_plan_backfill`
  removed.** Upstream renamed `planBackfill` to `planSnapshot`; the old
  method has no route. Use `try_plan_snapshot`.
- **Breaking: `Oauth.sign_in_body ~identifier`** (was `~username`).
  `@atproto/oauth-provider` 0.29 renamed the `~api/sign-in` field to
  `identifier` (a handle, email, or DID) and rejects any other key, so
  headless sign-in failed against current PDSes.
- The local TestNetwork runs `@atproto/dev-env` 0.8.6 (was 0.6.7),
  the PDS, AppView, and Ozone upstream ships now. It needs Node 24;
  CI and `scripts/local-atproto.sh` moved to it. The Ozone hop sends
  `refreshStats` `YYYY-MM-DD` dates no later than today, as current
  Ozone requires.
- The bundled permission sets in `Lexicon.official_lexicons` are the
  current upstream documents. `chat.bsky.authFullChatClient` had been
  cut to two methods, so `include:chat.bsky.authFullChatClient`
  expanded to far less than upstream grants; the `app.bsky` sets gain
  `app.bsky.actor.link`, `getGroupedNotifications`, drafts, age
  assurance, and `getEmbedExternalView`.

- **Spaces now track the merged protocol (breaking, experimental
  modules).** `Lt_hash`, `At_uri.Space`, `Space_commit`,
  `Space_credential`, `Space_xrpc`, and `Space_sync` move from the
  #5187 draft of proposal
  [0016](https://github.com/bluesky-social/proposals/blob/main/0016-permissioned-data/README.md)
  to permissioned data as merged in
  [bluesky-social/atproto#6031](https://github.com/bluesky-social/atproto/pull/6031)
  (`209184ef`, 2026-11-30). Wire formats are checked against that
  commit's test vectors. The draft API (signed commits, DPoP space
  credentials, two-root CARs, `at://{did}/space/...` URIs) is removed;
  it no longer matches any host. Still **experimental**, still a
  client: this library does not start or stub a space host. The space
  host now comes from the space DID, so `ATP_SPACE` /
  `ATP_SPACE_HOST` and `Space_xrpc.live_enabled` are gone. Unit tests
  are offline (upstream vectors and an in-process fake host); interop
  tests run against the official PDS as space host (see Added).
  - `At_uri.Space` — `at:space/{spaceDid}/{spaceType}/{skey}` space
    refs and `.../{authorDid}/{collection}/{rkey}` record URIs;
    `of_string_with_fragment` also takes a `#/json-pointer` fragment.
    The draft `at://{did}/space/{type}/{skey}` form is not a space URI
    and, like upstream strict validation, is rejected as a public one.
  - `Space_commit` — unsigned commit `{ver, repo, space, rev, data}`
    where `data` is `sha256` of the repo's LtHash state over
    `{collection}/{rkey}/{cid}`. JSON / DRISL forms; ops update the
    state incrementally.
  - `Space_credential` — delegation, space-credential (`cnf.kid`
    P-256 did:key, at most 1 h), and client-attestation JWTs. A
    credential is used with `Authorization: Atproto-Space-Credential`,
    `Atproto-Space-Audience`, and an RFC 9421 `ecdsa-p256-sha256`
    signature (`sign_headers` / `verify_headers`). Renewal tracking.
  - `Space_sync` — `atproto-space-repo` STAR snapshots (write, read,
    verify against a MAC), incremental `listRepoOps` apply from a known
    `{rev, state}` head with gap detection, and `atproto-space-meta`
    archives.
  - `Space_xrpc` — all 35 spaces NSIDs, routed as the reference
    `@atproto/lex-space` client does: session calls to the user's PDS
    (create / update / delete spaces, `update_policy`, writes, members,
    delegation token, import / export); `open_reader` and
    `open_client` (the user's own repo through the session, as
    `SpaceClient`), which obtain a credential from the space host
    (`authorizeSpaceSync`, optional `notify` registration; a
    `SpaceDeleted` drops it), sign every read, and retry once on 401
    with the host re-resolved. Commits, `getRepo`, `listRepoOps`, and
    other accounts' `getRecord` are MAC-verified under a fresh key share
    per attempt; a failed verification is retried once with the
    author's `#atproto_kem` key re-resolved, then raises
    `Space_sync.Verification_error`. `writers` / `records` page with a
    repeated-cursor guard, `repo_snapshot` / `pull_repo` sync a repo
    incrementally or as a verified snapshot, and `all_records` reads
    the whole writer set (skipping removed and unavailable repos).
    `get_blob` takes raw CIDs only and checks the bytes. Body builders
    and parsers for `notifySpaceUpdate` (open union),
    `confirmRegistration`, and `checkAccess`; malformed responses raise
    `Invalid`. Injectable transport and DID resolver (the default
    caches documents and re-resolves on `~refresh`).

- **`Oauth_scope` permission-set expansion follows upstream
  `IncludeScope`.** `expand_include` / `expand_include_nsid` /
  `scopes_of_permission` take the `include:` token's `?aud`: an `rpc`
  permission with `inheritAud` gets that audience and is dropped
  without one (it was widened to `aud=*`), and an `rpc` permission
  with any `aud` but `*` is dropped. Every collection / method / space
  type must be under the set's authority (`include:com.example.auth`
  no longer grants `repo:app.bsky.feed.post`). `repo` actions must be
  create / update / delete; unknown keys and malformed values drop the
  permission; `blob` / `account` / `identity` permissions never pass
  through a set. Output is one token per collection / method, granting
  the same as upstream's combined token.
- `Oauth_scope.parse` validates audiences as upstream: an `rpc` scope
  takes one `aud`, `*` or a `did:plc` / `did:web` with a `#fragment`;
  an `include` `aud` must be such a DID reference (`aud=*` is
  rejected) and other `include` parameters are rejected.
  `include?nsid=...` parses (`Oauth_scope.include_of`).

### Added

- Public-network examples with no session: `examples/did_document.ml`
  (read a `did:plc` document) and `examples/public_repo.ml` (resolve a
  handle to its PDS, then read the repo). The quick start shows real
  output, and `docs/WRITEUP.md` explains the design with measured
  results.
- **Current Bluesky lexicons** (bsky `cfaf2d9b`):
  - Post editing: `Feed.get_post_versions`
    (`app.bsky.feed.getPostVersions`); `edited_at` on post views and
    embedded records.
  - View counts and thread position: `view_count`, and
    `op_thread_post_index` / `op_thread_post_count` on feed items and
    embedded records; `hide_post_view_counts` in the app-state pref.
  - Timeline paging: `?since` and `start_cursor` on `getTimeline` /
    `getListFeed`; `?sort` on `getQuotes`; the
    `posts_and_replies_only` author-feed filter.
  - Profile links: the `app.bsky.actor.link` record
    (`Records.link` / `parse_link`), `links` on profile records
    (`Records.profile ?links`, new `Records.parse_profile`) and on
    detailed profile views.
  - `Notification.get_grouped_notifications`
    (`app.bsky.notification.getGroupedNotifications`), with all group
    kinds typed.
  - Atmosphere (cross-app) content: the ten
    `app.bsky.unspecced.getAtmosphere*` endpoints in `Unspecced`, and
    typed article / publication / gallery / livestream `data` on
    external embed views (`Embed.ext_view_data`);
    `getEmbedExternalView` takes `?canonical_uri` and no longer needs
    `uris`.
  - Feed interactions carry `viewContext` and `payload`, with the new
    `#interactionFollow` / `#interactionUnspecced` events.
- **Current Ozone lexicons** (atproto `ba4721bc`): the
  `tools.ozone.inbox.*` moderator inbox (14 methods, `Ozone.inbox_*`),
  `moderation.emitEvents`, `report.getStatGroupDetails`,
  `report.queryModeratorActivity`, `safelink.syncSource`,
  `server.getCapabilities`, and `team.listOnlineMembers`; queue
  `reporterTags` / `accountTags` / `recommendedLabels` /
  `strictAccess`; the new queue and report stats; `closeReports` /
  `createActivity` options; report appeal fields; safelink `source`;
  and the expanded `emitEvent#reportAction`.
- `Label.label_record_to_json` / `parse_label_record` for
  `com.atproto.label.record` (labels as records, for space repos).
- `Jetstream` v2 events expose `witnessed_at`.

- **Spaces interop tests against the official PDS.**
  `test/test_space_live.ml` drives `Space_xrpc` against
  `@atproto/pds` as space host, using `@atproto/dev-env`'s multi-PDS
  network (`scripts/local-spaces.sh`, `make test-spaces`, CI job
  `local-spaces`): KEM keys in DID documents, space management and
  members, own-repo writes and `applyWrites`, cross-PDS credentials
  and MAC-verified reads in both directions, snapshots and incremental
  sync, the writer set and `removeWriter`, `all_records`, space blobs,
  personalspace / memberspace access, public read, and deletion.
  Skips unless `ATP_SPACE_LOCAL=1`.
- `Space_mac` (experimental) — HPKE (DHKEM P-256, HKDF-SHA256,
  export-only) key encapsulation against an author's `#atproto_kem`
  key, `Accept-Signature` requests, and `hmac-sha256` RFC 9421 MACs over
  `Atproto-Space-Commit` / `Atproto-Space-Record`. Verified against
  the #6031 KEM and MAC vectors.
- `Star` — DASL STAR archives (`application/vnd.dasl.star`): read,
  fold, write, size limits. Passes the upstream valid / invalid
  interop fixtures (`test/fixtures/star`).
- `Structured_field` — RFC 9651 structured fields (dictionaries,
  lists, items, parameters, byte sequences), used by the space
  headers.
- `Did_plc.kem_key` — an account's `#atproto_kem` did:key, extracted
  as upstream `extractKemKey` / `formatDidVerificationMethod` do.
- `Oauth_scope.Space` (experimental) — `space:` OAuth permissions:
  parse, canonical format, matching (`read` implies `read_self`, writes
  need a collection, `manage` verbs), `scope_needed_for`,
  `resolve_authority`, `with_default_collections`. Generic
  `Oauth_scope.parse` now rejects malformed `space:` tokens.
  `include:` permission sets carry `space` permissions under the set's
  authority (`of_permission_set`, `of_scopes ~get_permission_set`,
  `expand_include`).
- `test_space_xrpc` checks `Space_xrpc.all_nsids` against the 35
  spaces NSIDs in the official pin.

### Fixed

- **MST nodes encode `l` and `t` as explicit nulls**, as the repository
  spec requires. Omitting them gave every node the library built a
  different CID from the reference implementation, so firehose commit
  inversion (`Firehose.verify_commit`) never matched `prevData` on the
  live network, and locally built trees never matched a PDS. The
  atproto-interop-tests commit-proof fixtures are now tests.
- Without a session or `~host`, `com.atproto.repo.*`, `server.*`,
  `temp.*`, and `identity.*` calls go to the entryway (`ATP_HOST`,
  default `bsky.social`) instead of the public AppView, which answers
  `describeRepo`, `listRecords`, `describeServer`, and the temp methods
  with 501. `Repo.describe_repo_parsed ~repo ()` and friends work
  without a host as documented (`Client.host_of` takes `?nsid`).
- Procedures with no input lexicon send no request body:
  `Server.request_email_update`, `request_email_confirmation`,
  `request_account_delete`, and `Chat.delete_account` sent `{}`, which
  the PDS rejects with 400 ("A request body was provided when none was
  expected"). The error used to be returned as JSON and went unnoticed.
- `Did_plc.resolve` fails on a DID the directory does not know (its
  404 `{"message": ...}` was parsed as an empty document), and
  `Did_web.resolve` fails on an HTTP error or a document whose `id` is
  not the DID.
- `Label.subscribe` / `subscribe_one` / `subscribe_url` default to
  Bluesky's moderation labeler (`Label.default_labeler_host`,
  `mod.bsky.app`). The old default, the relay, does not serve
  `subscribeLabels`.
- Public live hops (`ATP_PUBLIC=1`) fail on a failed assertion, a
  response the library cannot decode, or HTTP 400; they skip only when
  the network or the host is the likely cause. Several hops had been
  skipping on real failures (the MST encoding, the label host, wrong
  hosts in the `Temp` and did:web hops).
- `Jetstream.get_block_url` / `try_get_block` sent `name` / `index`;
  `getBlock` takes `segment` / `blockIndex`, so block downloads were
  rejected. Archive event times keep microseconds and a `Z` offset
  (they were cut to whole seconds with `-00:00`).
- Bundled lexicon excerpts for `chat.bsky.embed.joinLink`,
  `app.bsky.feed.getAuthorFeed`, and `chat.bsky.convo.defs` match
  upstream again.
- **Signing nonces and tokens use the system CSPRNG.** `K256.sign`
  drew ECDSA nonces from OCaml's non-cryptographic `Random`; it now
  uses deterministic RFC 6979 nonces (the published secp256k1 vectors
  are tests), and `K256.generate` uses `Mirage_crypto_rng`. This
  affects every ES256K signature the library makes (PLC operations,
  repo commits, labels, service auth, space tokens). `Xrpc.random_jti`
  repeated across runs (unseeded `Random`), so a space host could
  reject a second run's client attestation or delegation token as a
  replay; OAuth PKCE verifiers, DPoP `jti`s, and CSRF tokens moved to
  the CSPRNG too.
- `Dag_cbor` rejects lengths that overflow and nesting deeper than
  2048 with `Decode_error` (they raised `Invalid_argument` or could
  overflow the stack); `Star` frame lengths likewise. Decoding is now
  as strict as upstream's DRISL decoder (`strict`,
  `rejectDuplicateMapKeys`): an integer or length in a longer form
  than needed, a duplicate map key, or an integer outside int64 is a
  `Decode_error`, so each value has one accepted encoding.
- `Tid.now` is strictly increasing within a process (two calls in one
  microsecond collided) and its default clock id is drawn once per
  process from the CSPRNG (unseeded `Random` gave every process the
  same one).
- `Websocket` masking keys and handshake nonces come from the CSPRNG
  (RFC 6455 §5.3), not `Random`.
- `scripts/local-atproto.sh` installs the `@atproto/dev-env` pinned in
  `docker/dev-env/package.json` (with `npm ci`); it installed 0.6.4
  whatever the pin said, so the 0.6.7 bump never ran. It and
  `scripts/local-spaces.sh` reinstall whenever the lockfile or the
  Node ABI changes (a restored CI cache had kept an older dev-env
  whose native modules did not load). `DEV_ENV_VERSION` still
  overrides the pin for one run.
- `@lexicon-coverage` passes again: the `Repo` write helpers name
  their endpoints where the gate sees them. The dev-profile build no
  longer fails on two unregistered `test_auth` cases.
- Spaces hardening found in a conformance pass against `209184ef`:
  `Space_sync.verify_repo` checks the commit's MAC before reading any
  record; `parse_op_entry` validates `rev` / `collection` / `rkey` and
  requires `cid` / `prev`; `write_repo` refuses non-canonical records
  (an importing host would); `Space_commit.of_json` raises `Invalid`
  on bad base64; `Space_mac.header` combines repeated field lines and
  the MAC covers byte sequences as received
  (`Structured_field.reserialize_dictionary`); `Space_credential`
  checks the header `alg` against the key type, rejects an empty
  `aud`, accepts any finite number for `exp` / `iat`, requires a
  credential's issuer to be the space authority, and validates an
  attestation's `client_id` as a URI; `Oauth_scope.Space` leaves `%`
  unescaped and rejects `space:?spaceType=...`, as upstream.

### Notes

- Lexicon pins: bluesky-social/atproto
  [`ba4721bc`](https://github.com/bluesky-social/atproto/commit/ba4721bc410c3c3c9aba906497a3b24ba4f135d6)
  and bluesky-social/bsky
  [`cfaf2d9b`](https://github.com/bluesky-social/bsky/commit/cfaf2d9b0efd573fa142e42bb7c05dc9af55be8a)
  (was atproto `f0d4877a`). See Changed.
- Hosted-only products stay listed, not faked (see the 1.0.0 Notes
  below).
- Install docs lead with `opam install atproto` (**atproto.1.0.2** is
  on ocaml/opam-repository). README badges and the Documentation
  table link the [opam package
  page](https://opam.ocaml.org/packages/atproto/). Pin / git / local
  clone remains the development path.
- README voice pass: drop “packaged surface” and similar filler.
  Install line is `opam update && opam install atproto`.
- Docs UX: Pages root redirects to the package landing; odoc
  `index.mld` is a guided start page (install, first call, next
  modules). README badges and the Documentation table point at
  https://david-engelmann.github.io/atproto/atproto/.
  `doc/odoc-root-redirect.sh` writes a temp file and replaces
  dune's read-only root `index.html` (in-place `>` failed CI
  `lint-doc` after #251). Merge unblocks Pages deploy.
- README tighten: one **Client only** section (hosted clients +
  we do not run those servers); Quick start install once, Install
  keeps bounds / pin / dune; TestNetwork detail in
  [CONTRIBUTING](.github/CONTRIBUTING.md); examples table without
  the long code dump.
- Docs accuracy: quick start no longer says both calls hit AppView
  (`resolve_handle` is entryway / `ATP_HOST`). `ATP_LOCAL_PDS` vs
  `ATP_REQUIRE_LOCAL_PDS` documented. `ATP_PUSH_APP_ID` /
  `ATP_PUSH_PLATFORM`, `ATP_APPVIEW_DID`, and `PLC_ORIGIN` listed.

## [1.0.2] - 2026-09-10

Opam-health follow-up to tagged
[1.0.1](#101---2026-09-10). The 1.0.1 package built, linted, and
passed lower-bounds; opam-ci `tests` failed because unauthenticated
live hops (PLC directory, AppView, public PDS, firehose / Jetstream)
ran by default and only skipped on a caught exception.

**1.0.2** makes `opam install -t` / `dune build -p atproto @runtest`
offline-safe. **atproto.1.0.2** is on ocaml/opam-repository; it
supersedes
[ocaml/opam-repository#30703](https://github.com/ocaml/opam-repository/pull/30703).

No lexicon pin bump (official pin stays `f0d4877a`). Jane Street /
OCaml bounds are unchanged. No fake hosts.

### Added

- `ATP_PUBLIC` opt-in for unauthenticated public-internet live hops
  (`Auth.public_live_enabled`, shared `Public_live.skip_unless_public`).
  Truthy values: `1` / `true` / `yes` / `on`. Default unset skips
  those tests at the start. Local TestNetwork stays on
  `ATP_LOCAL_PDS`. Credential hops stay on `ATP_AUTH`. Hosted-only
  products stay on `ATP_SPACE` / `ATP_PHONE` / `ATP_PUSH` / `ATP_CHAT`

### Changed

- Package version `1.0.1` → `1.0.2` (`dune-project` /
  `atproto.opam`)
- `dune build -p atproto @runtest` / opam `with-test` is offline-safe
  when `ATP_PUBLIC` is unset
- GitHub Actions default TestSuite `build` does **not** set
  `ATP_PUBLIC`. Re-run public hops with `make test-public` or the
  optional **PublicLive** workflow (`workflow_dispatch` only)
- Public docs rewritten for third-party readers
  ([#244](https://github.com/david-engelmann/atproto/pull/244)):
  README product pitch and module map, warmer odoc landing,
  `AGENTS.md`
- Pin-first install, quick-start public-network note (`ATP_PUBLIC`
  gates tests only), examples index includes
  `examples/client-metadata.json`, LICENSE / Issues / SECURITY
  links, and a product-pitch opam description

### Notes

- Experimental 0016 helpers stay under [Unreleased](#unreleased)

## [1.0.1] - 2026-09-10

Released as tag
[`1.0.1`](https://github.com/david-engelmann/atproto/releases/tag/1.0.1)
(`53ffbc2` / [#243](https://github.com/david-engelmann/atproto/pull/243)).
Public opam publish:
[ocaml/opam-repository#30703](https://github.com/ocaml/opam-repository/pull/30703)
(open; supersedes #30698).

Packaging fix so opam-ci can install and test the package. The
1.0.0 submission built on 4.14 / 5.2 but failed on the lexicon
coverage gate under `with-test`, unbounded `digestif` /
`mirage-crypto-ec` lower bounds, and a redundant `version:` field
in the submitted opam file. OCaml 5.4+ remains out of range
(Jane Street v0.17).

No lexicon pin bump (official pin stays `f0d4877a`). Jane Street /
OCaml bounds are unchanged. Experimental 0016 helpers are
documented under [Unreleased](#unreleased) — present on this tree,
not a product API.

### Changed

- Package version `1.0.0` → `1.0.1` (`dune-project` /
  `atproto.opam`)
- `digestif` lower bound `>= 1.1.2` (`Digestif.SHA256` /
  `digest_string` / `hmac_string` / `to_raw_string`; unbounded
  digestif can solve to 0.5-era and fail with `Unbound module
  Digestif`)
- `mirage-crypto-ec` and `mirage-crypto-rng` lower bounds `>= 1.2.0`.
  `P256.Dsa.pub_of_octets` is the 1.x octets API (1.0.0+; 0.11 used
  `of_cstruct`). This repo also calls
  `Mirage_crypto_rng_unix.use_default` (added in 1.2.0). The 1.x
  mirage-crypto packages pin each other, so 1.2.0 is the coherent
  floor
- Official NSID coverage (`test_lexicon_coverage`) moves off
  `@runtest` to `@lexicon-coverage`. `dune build -p atproto
  @runtest` / opam `with-test` run unit tests only. TestSuite still
  runs the gate (`dune build @lexicon-coverage`)

### Notes

- opam-repository submissions should **omit** the redundant
  `version:` field (`opam lint`). Keep `(version ...)` in
  `dune-project`; the in-repo generated `atproto.opam` may still
  carry `version:`
- No `x-ci-accept-failures`. The coverage gate is not deleted
- Experimental 0016 helpers stay under [Unreleased](#unreleased)

## [1.0.0] - 2026-09-09

First stable packaged surface, tagged at
[`1.0.0`](https://github.com/david-engelmann/atproto/releases/tag/1.0.0)
(`8a1b866` / [#237](https://github.com/david-engelmann/atproto/pull/237)).
What is new since tagged **0.1.0**
(`8f44fb9` / [#228](https://github.com/david-engelmann/atproto/pull/228)).
The first 1.0.0 opam-repository submission was
[#30698](https://github.com/ocaml/opam-repository/pull/30698)
(superseded by [1.0.1](#101---2026-09-10) / #30703). The 0.1.0
opam-repository PR
[#30695](https://github.com/ocaml/opam-repository/pull/30695) is
separate.

Requires OCaml `>= 4.14.1` and `< 5.4` (CI `build`: 4.14.1 and 5.3.0).
Jane Street `core` / `async` / `ppx_jane` / `zstandard` are
`>= v0.16.0` and `< v0.18~` (v0.16 on 4.14, v0.17 on 5.1–5.3).
ocamlformat stays **0.25.1**. Official lexicon pin stays `f0d4877a`
(no bump in [#229](https://github.com/david-engelmann/atproto/pull/229)–[#236](https://github.com/david-engelmann/atproto/pull/236)).
System libzstd is required for Jetstream dict-zstd (Ubuntu/Debian
`libzstd-dev`, Homebrew `zstd`).

A GitHub pin is the 1.0.0 development surface:

```shell
opam pin add atproto git+https://github.com/david-engelmann/atproto.git
```

### Added

#### OCaml 5 / packaging

- OCaml 5 / packaging modernization
  ([#229](https://github.com/david-engelmann/atproto/pull/229)): dune
  lang 3.11, OCaml `>= 4.14.1` and `< 5.4`, Jane Street
  `>= v0.16.0` and `< v0.18~`, CI `build` on 4.14.1 + 5.3.0.
  ocamlformat stays **0.25.1**. Public Jane Street v0.17 does not
  support OCaml 5.4+; 5.0 is untested (v0.17 needs 5.1+)

#### HTTPS OAuth

- Public HTTPS client-metadata + production browser-login path
  ([#230](https://github.com/david-engelmann/atproto/pull/230)):
  `https_client_id` / `public_https_metadata` /
  `validate_https_metadata` / `metadata_document` /
  `metadata_http_response` / `fetch_client_metadata` /
  `start_browser_login` / `complete_browser_login`.
  `examples/oauth_https_metadata.ml` is offline scaffolding.
  **The application still hosts the HTTPS document and redirect URI.**
  This library does not host a login UI

#### Chat (hosted `chat.bsky.*`)

- Hosted Bluesky chat client
  ([#231](https://github.com/david-engelmann/atproto/pull/231)):
  `Oauth.default_chat_scope` / `Oauth_scope.has_chat` /
  `Chat.service_aud` / `list_convos_body` / `list_convos_service` /
  `get_messages_service` / `send_message_service` on `api.bsky.chat`.
  `examples/chat_production.ml` is offline wiring.
  **No OSS chat backend** is started or stubbed

#### Video (hosted `app.bsky.video.*`)

- Hosted Bluesky video client
  ([#232](https://github.com/david-engelmann/atproto/pull/232)):
  `Video.pds_audience` from `#atproto_pds` /
  `upload_service_auth_body` / `mint_upload_token` /
  `get_upload_limits_service` / `get_job_status_body` /
  `upload_video_body` / `part_slice` / `embed_of_blob` /
  `embed_of_job`. `examples/video_production.ml` is offline wiring.
  **No hosted transcoder** is started or stubbed

#### Repo_sync / TAP-like indexer

- Library-ready indexer / backfill path
  ([#233](https://github.com/david-engelmann/atproto/pull/233)):
  `Repo_sync.export_record_proof` / `export_record_proof_bytes` /
  `walk_json` / `record_json` / `status_to_string`,
  `Dag_cbor.to_yojson`. `examples/repo_sync_indexer.ml` is an
  offline fixture sketch. **Not a hosted Tap**

#### Jetstream archive token

- Archive HTTP operator-token env
  ([#234](https://github.com/david-engelmann/atproto/pull/234)):
  `JETSTREAM_API_KEY` / `JETSTREAM_ARCHIVE_TOKEN` / `~token` →
  `Authorization: Bearer`; `require_archive_token` /
  `~require_token`. `examples/jetstream_archive.ml` is offline
  wiring. **The operator must supply the key.** This library does
  not invent one

#### Phone / contacts / push

- Hosted phone / contacts / push client
  ([#235](https://github.com/david-engelmann/atproto/pull/235)):
  `Contact.get_matches_body` / `get_matches_appview` / `*_service`,
  `Notification.register_push_body` / `unregister_push_body` /
  `platform_ios` / `effective_push_proxy` / `Xrpc.notif_proxy`,
  `ATP_PHONE` / `ATP_PUSH` skip gates.
  `examples/contacts_production.ml` is offline wiring.
  **No SMS gateway and no APNs/FCM.**
  `requestPhoneVerification` is not faked

#### Docs

- Human-readable Keep a Changelog history
  ([#236](https://github.com/david-engelmann/atproto/pull/236)):
  `## [0.1.0]` thematic sections for the tagged RC. This **1.0.0**
  section is the packaged surface since that tag

### Changed

- Package version `0.1.0` → `1.0.0` (`dune-project` /
  `atproto.opam`)
- OCaml upper bound lifted from `< 5.0` to `< 5.4`
  ([#229](https://github.com/david-engelmann/atproto/pull/229))

### Fixed

- CI `Install libzstd` drops every GitHub-runner apt source that
  points at `dl.google.com`, so a stale Packages hash cannot fail
  required jobs
  ([#230](https://github.com/david-engelmann/atproto/pull/230))

### Notes

Honesty constraints for this 1.0.0 surface:

- **No fake OSS chat backend**, video transcoder, Tap host, SMS
  gateway, or APNs/FCM push backend
- **The app still hosts** HTTPS `client-metadata.json` (that URL is
  `client_id`) and receives the browser redirect
- **Jetstream archive HTTP** on Bluesky-hosted instances needs an
  operator API key (`JETSTREAM_API_KEY` / `JETSTREAM_ARCHIVE_TOKEN`,
  or `~token`). The library does not invent one
- **No lexicon pin bump** in the #229–#236 series (pin stays
  `f0d4877a`). Newly published official lexicons after that SHA
  fail the coverage gate until the snapshot and bindings (or an
  explicit skip) are updated
- Hosted-only SMS / APNs-FCM / unhosted feed generator stay listed
  not faked (`requestPhoneVerification` is not faked)

### Not in this release

- An application still has to host the HTTPS `client-metadata.json`
  and receive the browser redirect (this library builds/validates
  the document and drives authorize → code → token; it does not
  host them or a login UI)
- Hosted Tap service (the indexer / backfill library path is
  documented and library-ready; this package still does not fake
  a Tap host)
- Hosted video transcoder (the production client path is documented
  and library-ready; this package still does not fake a local
  transcoder)
- Official OSS chat backend (TestNetwork does not start one). The
  production hosted path is documented and library-ready; this
  package still does not fake a local chat service
- Newly published official lexicons after bluesky-social/atproto
  `f0d4877a` — the coverage gate fails until the pin snapshot and
  bindings (or an explicit skip) are updated
- Jetstream archive HTTP download on Bluesky-hosted instances still
  requires the operator to supply an API key
- Hosted SMS / phone-verification gateway (the production client
  path is documented and library-ready; this package still does
  not fake `requestPhoneVerification` or a local SMS service)
- Official OSS push gateway (official Bluesky push is closed to
  the official app; the production client path is documented and
  library-ready; this package still does not fake APNs/FCM)
- Permissioned data / spaces / LtHash (no stable public spec yet)

## [0.1.0] - 2026-09-09

First public opam release candidate, tagged at
[#228](https://github.com/david-engelmann/atproto/pull/228)
(`8f44fb9`). The packaged GitHub surface is now [1.0.0](#100---2026-09-09).

The 0.1.0 opam-repository PR
[#30695](https://github.com/ocaml/opam-repository/pull/30695) was
superseded by 1.0.0 / 1.0.1. A GitHub pin still works for
development:

```shell
opam pin add atproto git+https://github.com/david-engelmann/atproto.git
```

Requires OCaml `>= 4.14.1` and `< 5.4` (CI `build`: 4.14.1 and 5.3.0).
Jane Street `core` / `async` / `ppx_jane` / `zstandard` are
`>= v0.16.0` and `< v0.18~` (v0.16 on 4.14, v0.17 on 5.1–5.3). System
libzstd is required for Jetstream dict-zstd (Ubuntu/Debian
`libzstd-dev`, Homebrew `zstd`).

The first installable cut was 2026-09-03. Work in
[#229](https://github.com/david-engelmann/atproto/pull/229)–[#236](https://github.com/david-engelmann/atproto/pull/236)
shipped on main after the 0.1.0 tag while the package version was
still 0.1.0; that wave is packaged as [1.0.0](#100---2026-09-09).
The sections below remain the human-readable 0.1.0-era history
(through [#235](https://github.com/david-engelmann/atproto/pull/235)).

### Added

#### Protocol client

- XRPC GET/POST (Cohttp) plus HTTP/2 TLS (`Http_client`) for public HTTPS
- Session / JWT (`Auth`, `Session`), including `authFactorToken` /
  `allowTakendown` and typed `getSession`
- AppView: actor, feed, graph, bookmark, notification, labeler, unspecced,
  drafts, contacts, age assurance
- Repo writes and typed record builders (`Repo`, `Records`)
- Identity, DID PLC/web/key, CID/CAR/DAG-CBOR, MST, TID, AT URI, firehose
- Lexicon 1 parse / validate / `to_ocaml`, including bundled official
  documents (pin `f0d4877a`)
- `site.standard.*` and `com.germnetwork.declaration` record builders
- `com.atproto.admin` and `com.atproto.temp` clients (no invented
  operator session)
- Local TestNetwork via published `@atproto/dev-env@0.6.4`
  (`make test-pds` / `ATP_REQUIRE_LOCAL_PDS=1`)

#### OAuth / DPoP

- PKCE S256, DPoP ES256 + nonce, PAR, token, refresh, RFC 7009 revoke,
  granular scopes, official `app.bsky.auth*` /
  `chat.bsky.authFullChatClient` permission-sets
- Public HTTPS client-metadata + production browser-login path
  ([#230](https://github.com/david-engelmann/atproto/pull/230)):
  `https_client_id` / `public_https_metadata` /
  `validate_https_metadata` / `metadata_document` /
  `metadata_http_response` / `fetch_client_metadata` /
  `start_browser_login` / `complete_browser_login`.
  `examples/oauth_https_metadata.ml` is offline scaffolding.
  **The application still hosts the HTTPS document and redirect URI.**
  This library does not host a login UI.
- Local TestNetwork loopback metadata, AS discovery, PAR, authorize GET,
  `~api/sign-in` / `~api/consent` with real cookies, DPoP `getSession`,
  AppView / Ozone `getServiceAuth` (DPoP cannot be proxied)
- Chat-capable scopes
  ([#231](https://github.com/david-engelmann/atproto/pull/231)):
  `Oauth.default_chat_scope` / `Oauth_scope.has_chat` /
  `full_chat_client_scope`. `Oauth.default_scope` is not enough for DMs.

#### Chat (hosted `chat.bsky.*`)

- Hosted Bluesky chat client
  ([#231](https://github.com/david-engelmann/atproto/pull/231)):
  `Chat.service_aud` / `default_host` / `ATP_CHAT_HOST`,
  query-pair helpers shared with service-auth `list_convos_service` /
  `get_convo_service` / `get_messages_service` / `send_message_service`
  on `api.bsky.chat`. Password sessions still send `atproto-proxy`.
  `examples/chat_production.ml` is offline wiring.
- **No OSS chat backend** is started or stubbed. Official TestNetwork
  0.6.4 still has none (`ozone.chatUrl` = `localhost:2590`, “must run
  separate chat service”). Live DM tests stay skippable unless
  `ATP_AUTH` has a chat/DM scope or `ATP_CHAT=1`.

#### Video (hosted `app.bsky.video.*`)

- Hosted Bluesky video client
  ([#232](https://github.com/david-engelmann/atproto/pull/232)):
  `Video.pds_audience` (session `#atproto_pds`, not
  `did:web:video.bsky.app`), `upload_service_auth_body` /
  `mint_upload_token` (`lxm` = `com.atproto.repo.uploadBlob`),
  `get_upload_limits_service`, job / multipart helpers (`part_slice`),
  `embed_of_blob` / `embed_of_job` (create embed is the blob ref, not
  the playlist). `examples/video_production.ml` is offline wiring.
- **No hosted transcoder** is started or stubbed. Official TestNetwork
  still has none. Live `getUploadLimits` stays skippable unless
  `ATP_AUTH` is a real credential.

#### Repo_sync / TAP-like indexer

- Library-ready indexer / backfill path
  ([#233](https://github.com/david-engelmann/atproto/pull/233)):
  `Repo_sync.export_record_proof` / `export_record_proof_bytes` /
  `walk_json` / `record_json` / `status_to_string`,
  `Dag_cbor.to_yojson`, firehose apply, `#sync` desync, Sync 1.1
  export, offline `write_signed_repo`.
  `examples/repo_sync_indexer.ml` is an offline fixture sketch.
- **Not a hosted Tap.** Official TestNetwork is a local PDS + AppView +
  Ozone stack, not a Tap host.

#### Jetstream

- v2 live tail, collection/DID/kind filters, seq + unix-µs cursors,
  reconnect/dedupe, v1 `/subscribe` compat
- Live dict-zstd `subscribeEvents`
  ([#109](https://github.com/david-engelmann/atproto/pull/109)): Jane
  Street `zstandard`, `getZstdDictionary`, v2 `zstdDictionary=<id>`
- v2 `subscribe` / `subscribe_one` offer
  `Sec-WebSocket-Protocol: xrpc.v1.json`
  ([#110](https://github.com/david-engelmann/atproto/pull/110)); RFC
  6455 §4.1 echo required. Unoffered connections unchanged. v2 stays
  server-push only
- Archive HTTP operator-token env
  ([#234](https://github.com/david-engelmann/atproto/pull/234)):
  `JETSTREAM_API_KEY` / `JETSTREAM_ARCHIVE_TOKEN` / `~token` →
  `Authorization: Bearer`; `require_archive_token` /
  `~require_token`. `examples/jetstream_archive.ml` is offline wiring.
  **The operator must supply the key.** This library does not invent
  one. Live `subscribeEvents` stays unauthenticated. Self-hosted
  archives may omit the key.

#### Phone / contacts / push (hosted AppView)

- Hosted phone / contacts / push client
  ([#235](https://github.com/david-engelmann/atproto/pull/235)):
  `Contact.get_matches_body` / `get_matches_appview` / `*_service`,
  `Notification.register_push_body` / `unregister_push_body` /
  `platform_ios` / `effective_push_proxy` / `Xrpc.notif_proxy`,
  `ATP_PHONE` / `ATP_PUSH` skip gates.
  `examples/contacts_production.ml` is offline wiring.
- **No SMS gateway and no APNs/FCM.** Official TestNetwork still has
  no phone or push service. `requestPhoneVerification` is not faked.
  Official Bluesky push is closed to the official app; third-party
  clients host their own gateway.

#### Ozone

- Typed encodings: `emit_event` / `emit_event_service_typed`
  ([#187](https://github.com/david-engelmann/atproto/pull/187),
  [#188](https://github.com/david-engelmann/atproto/pull/188)),
  `get_account_preferences` via `Actor.preferences`
  ([#186](https://github.com/david-engelmann/atproto/pull/186)),
  `create_activity`
  ([#191](https://github.com/david-engelmann/atproto/pull/191)),
  `schedule_action`
  ([#196](https://github.com/david-engelmann/atproto/pull/196)). Raw
  Yojson siblings stay unchanged.
- Yojson body / query-pair helpers for scheduled actions, communication
  templates, safelink, report, set/setting/team, queue, `query_events` /
  `query_statuses`, leftover `query_reports` / `search_repos`
  ([#197](https://github.com/david-engelmann/atproto/pull/197),
  [#211](https://github.com/david-engelmann/atproto/pull/211)–[#216](https://github.com/david-engelmann/atproto/pull/216),
  [#219](https://github.com/david-engelmann/atproto/pull/219),
  [#225](https://github.com/david-engelmann/atproto/pull/225)).
  Queue assign/unassign/route only — not `report.assignModerator`.
  Does not invent leftover unused `managerRole` / `lang`.
- Live TestNetwork hops for communication templates / sets
  ([#119](https://github.com/david-engelmann/atproto/pull/119)), leftover
  queue / report / setting NSIDs
  ([#123](https://github.com/david-engelmann/atproto/pull/123),
  [#129](https://github.com/david-engelmann/atproto/pull/129),
  [#154](https://github.com/david-engelmann/atproto/pull/154)),
  `getAccountPreferences`
  ([#137](https://github.com/david-engelmann/atproto/pull/137)). Skip
  when the NSID is not served or TestNetwork policy applies. Does not
  fake a hosted ozone store.

#### Client XRPC migration and leftover helpers

JSON XRPC that still hand-rolled Cohttp now shares `Client.get_json` /
`Client.get_text` / `Client.post_json` and query-pair or POST body
helpers. Public signatures and parse types stay unchanged unless noted.
Binary `upload_blob` / `import_repo` and Sync CAR stay Cohttp.

- Repo create/put/delete Yojson helpers and `blob_ref_to_json`
  ([#192](https://github.com/david-engelmann/atproto/pull/192)–[#194](https://github.com/david-engelmann/atproto/pull/194))
- Moderation `create_report` Yojson bodies
  ([#195](https://github.com/david-engelmann/atproto/pull/195))
- Graph mute/unmute Client + list/thread mute bodies
  ([#198](https://github.com/david-engelmann/atproto/pull/198),
  [#209](https://github.com/david-engelmann/atproto/pull/209))
- Label `queryLabels`, Actor profile/search/suggestions
  ([#199](https://github.com/david-engelmann/atproto/pull/199),
  [#200](https://github.com/david-engelmann/atproto/pull/200))
- Repo / Feed / Notification / Server / Session / Identity / Sync /
  `getServiceAuth` leftover JSON via Client
  ([#201](https://github.com/david-engelmann/atproto/pull/201)–[#208](https://github.com/david-engelmann/atproto/pull/208))
- Notification `putPreferences` v1 + `putActivitySubscription` bodies
  ([#210](https://github.com/david-engelmann/atproto/pull/210)); leftover
  `list_notifications` query pairs
  ([#226](https://github.com/david-engelmann/atproto/pull/226))
- Label `label_value_definition` encode + Labeler `policies_to_json`
  ([#217](https://github.com/david-engelmann/atproto/pull/217))
- Site typed record encodes
  ([#218](https://github.com/david-engelmann/atproto/pull/218))
- Typed Actor `putPreferences` and Draft create/update
  ([#185](https://github.com/david-engelmann/atproto/pull/185),
  [#190](https://github.com/david-engelmann/atproto/pull/190))
- Xrpc `x-atproto-bsky-topics` helpers
  ([#189](https://github.com/david-engelmann/atproto/pull/189))
- Feed / Graph / Unspecced leftover AppView query-pair helpers
  ([#220](https://github.com/david-engelmann/atproto/pull/220)–[#224](https://github.com/david-engelmann/atproto/pull/224),
  [#227](https://github.com/david-engelmann/atproto/pull/227)):
  currently sent fields only; no leftover unused lexicon fields
  invented

#### Local TestNetwork coverage

Live hops against `@atproto/dev-env@0.6.4`. Skip only when the NSID is
not served or TestNetwork policy applies (email-token, UpstreamFailure,
feature-disabled). Throwaway accounts never use `alice.test` for
destructive calls. Hosted chat / video / Tap / SMS / push stay listed
not faked.

- PDS handle update, activate/deactivate, AppView drafts / list feed /
  mute list / notification prefs
  ([#116](https://github.com/david-engelmann/atproto/pull/116))
- Leftover AppView / PDS / ozone NSIDs after that
  ([#123](https://github.com/david-engelmann/atproto/pull/123),
  [#129](https://github.com/david-engelmann/atproto/pull/129))
- Remaining `com.atproto.admin` / `com.atproto.server` /
  `com.atproto.temp` operator NSIDs
  ([#150](https://github.com/david-engelmann/atproto/pull/150),
  [#152](https://github.com/david-engelmann/atproto/pull/152),
  [#162](https://github.com/david-engelmann/atproto/pull/162))
- AppView `sendInteractions` / `describeFeedGenerator` /
  `putPreferences` v1, leftover `getFeedSkeleton`, unspecced
  age-assurance
  ([#153](https://github.com/david-engelmann/atproto/pull/153),
  [#163](https://github.com/david-engelmann/atproto/pull/163),
  [#168](https://github.com/david-engelmann/atproto/pull/168))
- `interestsPref.updatedAt` get/put preferences hops
  ([#184](https://github.com/david-engelmann/atproto/pull/184);
  parse shipped in [#181](https://github.com/david-engelmann/atproto/pull/181))

#### Docs, CI, and packaging

- odoc HTML on GitHub Pages
  ([#112](https://github.com/david-engelmann/atproto/pull/112),
  [#113](https://github.com/david-engelmann/atproto/pull/113)):
  https://david-engelmann.github.io/atproto/
- Function-level odoc and landing-map sweep across public modules
  ([#114](https://github.com/david-engelmann/atproto/pull/114),
  [#117](https://github.com/david-engelmann/atproto/pull/117),
  [#122](https://github.com/david-engelmann/atproto/pull/122),
  [#125](https://github.com/david-engelmann/atproto/pull/125)–[#126](https://github.com/david-engelmann/atproto/pull/126),
  [#128](https://github.com/david-engelmann/atproto/pull/128),
  [#130](https://github.com/david-engelmann/atproto/pull/130)–[#136](https://github.com/david-engelmann/atproto/pull/136),
  [#138](https://github.com/david-engelmann/atproto/pull/138),
  [#140](https://github.com/david-engelmann/atproto/pull/140)–[#149](https://github.com/david-engelmann/atproto/pull/149),
  [#151](https://github.com/david-engelmann/atproto/pull/151),
  [#156](https://github.com/david-engelmann/atproto/pull/156)–[#161](https://github.com/david-engelmann/atproto/pull/161),
  [#165](https://github.com/david-engelmann/atproto/pull/165)–[#166](https://github.com/david-engelmann/atproto/pull/166),
  [#170](https://github.com/david-engelmann/atproto/pull/170),
  [#177](https://github.com/david-engelmann/atproto/pull/177))
- Compiled-only `examples/offline.ml` constructor/parser coverage
  ([#171](https://github.com/david-engelmann/atproto/pull/171))
- Installed-package consumer smoke
  ([#172](https://github.com/david-engelmann/atproto/pull/172)) — not
  an opam-repository publish
- libzstd install notes
  ([#174](https://github.com/david-engelmann/atproto/pull/174),
  [#176](https://github.com/david-engelmann/atproto/pull/176))
- merge-when-green squash automation
  ([#179](https://github.com/david-engelmann/atproto/pull/179));
  lexicon-pin drift is advisory and must not deadlock merges
  ([#182](https://github.com/david-engelmann/atproto/pull/182))
- Lexicon pin `f0d4877a` for actor interests `updatedAt`
  ([#132](https://github.com/david-engelmann/atproto/pull/132),
  [#181](https://github.com/david-engelmann/atproto/pull/181))
- Docs-only notes hygiene PRs that previously restated this file
  ([#121](https://github.com/david-engelmann/atproto/pull/121),
  [#127](https://github.com/david-engelmann/atproto/pull/127),
  [#139](https://github.com/david-engelmann/atproto/pull/139),
  [#155](https://github.com/david-engelmann/atproto/pull/155),
  [#164](https://github.com/david-engelmann/atproto/pull/164),
  [#167](https://github.com/david-engelmann/atproto/pull/167),
  [#169](https://github.com/david-engelmann/atproto/pull/169),
  [#173](https://github.com/david-engelmann/atproto/pull/173),
  [#175](https://github.com/david-engelmann/atproto/pull/175),
  [#178](https://github.com/david-engelmann/atproto/pull/178),
  [#180](https://github.com/david-engelmann/atproto/pull/180),
  [#183](https://github.com/david-engelmann/atproto/pull/183))
- opam-repository publish prep
  ([#228](https://github.com/david-engelmann/atproto/pull/228)):
  package description / README / CONTRIBUTING / odoc landing say the
  package is published on opam-repository
- OCaml 5 / packaging modernization hop toward 1.0.0
  ([#229](https://github.com/david-engelmann/atproto/pull/229)): dune
  lang 3.11, OCaml `>= 4.14.1` and `< 5.4`, Jane Street
  `>= v0.16.0` and `< v0.18~`, CI `build` on 4.14.1 + 5.3.0.
  ocamlformat stays **0.25.1**. Package version stays `0.1.0`

### Changed

- OCaml upper bound lifted from `< 5.0` to `< 5.4`
  ([#229](https://github.com/david-engelmann/atproto/pull/229)). Public
  Jane Street v0.17 does not support OCaml 5.4+; 5.0 is untested
  (v0.17 needs 5.1+)
- Leftover JSON XRPC callers share `Client` helpers and `*_body`
  query/POST builders instead of hand-rolled Cohttp
  ([#192](https://github.com/david-engelmann/atproto/pull/192)–[#227](https://github.com/david-engelmann/atproto/pull/227)).
  Empty procedure output stays `""`. String create/put/delete record
  APIs stay
- `Ozone.get_account_preferences` preferences are
  `Actor.preference list` (compile-breaking; no backwards-compat)
  ([#186](https://github.com/david-engelmann/atproto/pull/186))

### Fixed

- CI `Install libzstd` drops every GitHub-runner apt source that
  points at `dl.google.com`, so a stale Packages hash cannot fail
  required jobs
  ([#230](https://github.com/david-engelmann/atproto/pull/230))
- `Identity.resolve_did` / `resolve_identity` fall back to PLC /
  `did:web` when the host returns `MethodNotImplemented` (PDS 0.5.x
  and current entryway)

### Notes

Honesty constraints for this 0.1.0 surface:

- **No fake OSS chat backend**, video transcoder, Tap host, SMS
  gateway, or APNs/FCM push backend
- **The app still hosts** HTTPS `client-metadata.json` (that URL is
  `client_id`) and receives the browser redirect
- **Jetstream archive HTTP** on Bluesky-hosted instances needs an
  operator API key (`JETSTREAM_API_KEY` / `JETSTREAM_ARCHIVE_TOKEN`,
  or `~token`). The library does not invent one
- **No lexicon pin bump** in the #228–#235 production-path series
  (pin stays `f0d4877a`). Newly published official lexicons after
  that SHA fail the coverage gate until the snapshot and bindings
  (or an explicit skip) are updated
- Hosted-only SMS / APNs-FCM / unhosted feed generator stay listed
  not faked (`requestPhoneVerification` is not faked)

`examples/offline.ml` typechecks against the public API under
`dune build` / `dune runtest`.

#### PR index (#112–#235)

Grouped so the old “on top of #N” sentence is recoverable without
rereading it:

| Theme | Pull requests |
| --- | --- |
| Docs / Pages / odoc / CI | [#112](https://github.com/david-engelmann/atproto/pull/112)–[#114](https://github.com/david-engelmann/atproto/pull/114), [#117](https://github.com/david-engelmann/atproto/pull/117), [#120](https://github.com/david-engelmann/atproto/pull/120)–[#122](https://github.com/david-engelmann/atproto/pull/122), [#125](https://github.com/david-engelmann/atproto/pull/125)–[#128](https://github.com/david-engelmann/atproto/pull/128), [#130](https://github.com/david-engelmann/atproto/pull/130)–[#136](https://github.com/david-engelmann/atproto/pull/136), [#138](https://github.com/david-engelmann/atproto/pull/138)–[#149](https://github.com/david-engelmann/atproto/pull/149), [#151](https://github.com/david-engelmann/atproto/pull/151), [#155](https://github.com/david-engelmann/atproto/pull/155)–[#161](https://github.com/david-engelmann/atproto/pull/161), [#164](https://github.com/david-engelmann/atproto/pull/164)–[#183](https://github.com/david-engelmann/atproto/pull/183) |
| Live TestNetwork leftovers | [#116](https://github.com/david-engelmann/atproto/pull/116), [#119](https://github.com/david-engelmann/atproto/pull/119), [#123](https://github.com/david-engelmann/atproto/pull/123), [#129](https://github.com/david-engelmann/atproto/pull/129), [#137](https://github.com/david-engelmann/atproto/pull/137), [#150](https://github.com/david-engelmann/atproto/pull/150), [#152](https://github.com/david-engelmann/atproto/pull/152)–[#154](https://github.com/david-engelmann/atproto/pull/154), [#162](https://github.com/david-engelmann/atproto/pull/162)–[#163](https://github.com/david-engelmann/atproto/pull/163), [#168](https://github.com/david-engelmann/atproto/pull/168), [#184](https://github.com/david-engelmann/atproto/pull/184) |
| Lexicon pin `f0d4877a` | [#132](https://github.com/david-engelmann/atproto/pull/132), [#181](https://github.com/david-engelmann/atproto/pull/181)–[#182](https://github.com/david-engelmann/atproto/pull/182) |
| Typed encodings / leftover Client helpers | [#185](https://github.com/david-engelmann/atproto/pull/185)–[#227](https://github.com/david-engelmann/atproto/pull/227) |
| Packaging / OCaml 5 | [#228](https://github.com/david-engelmann/atproto/pull/228)–[#229](https://github.com/david-engelmann/atproto/pull/229) |
| OAuth HTTPS metadata | [#230](https://github.com/david-engelmann/atproto/pull/230) |
| Hosted chat | [#231](https://github.com/david-engelmann/atproto/pull/231) |
| Hosted video | [#232](https://github.com/david-engelmann/atproto/pull/232) |
| Repo_sync / TAP-like indexer | [#233](https://github.com/david-engelmann/atproto/pull/233) |
| Jetstream archive token | [#234](https://github.com/david-engelmann/atproto/pull/234) |
| Phone / contacts / push | [#235](https://github.com/david-engelmann/atproto/pull/235) |

Earlier Jetstream work that shipped in the 2026-09-03 cut:
[#109](https://github.com/david-engelmann/atproto/pull/109)–[#110](https://github.com/david-engelmann/atproto/pull/110).

### Not in this release

- An application still has to host the HTTPS `client-metadata.json`
  and receive the browser redirect (this library builds/validates
  the document and drives authorize → code → token; it does not
  host them or a login UI)
- Hosted Tap service (the indexer / backfill library path is
  documented and library-ready; this package still does not fake
  a Tap host)
- Hosted video transcoder (the production client path is documented
  and library-ready; this package still does not fake a local
  transcoder)
- Official OSS chat backend (TestNetwork does not start one). The
  production hosted path is documented and library-ready; this
  package still does not fake a local chat service
- Newly published official lexicons after bluesky-social/atproto
  `f0d4877a` — the coverage gate fails until the pin snapshot and
  bindings (or an explicit skip) are updated
- Jetstream archive HTTP download on Bluesky-hosted instances still
  requires the operator to supply an API key. Live compressed
  `subscribeEvents` and `xrpc.v1.json` are implemented. Self-hosted
  archives may omit the key
- Hosted SMS / phone-verification gateway (the production client
  path is documented and library-ready; this package still does
  not fake `requestPhoneVerification` or a local SMS service)
- Official OSS push gateway (official Bluesky push is closed to
  the official app; the production client path is documented and
  library-ready; this package still does not fake APNs/FCM)
- Permissioned data / spaces / LtHash (no stable public spec yet)
