# atproto

Typed OCaml client for the [AT Protocol](https://atproto.com).

[![release](https://img.shields.io/github/v/release/david-engelmann/atproto?label=release&color=orange)](https://github.com/david-engelmann/atproto/releases)
[![opam](https://img.shields.io/badge/opam-atproto-orange)](https://opam.ocaml.org/packages/atproto/)
[![docs](https://img.shields.io/badge/docs-odoc-informational)](https://david-engelmann.github.io/atproto/atproto/)
[![TestSuite](https://github.com/david-engelmann/atproto/actions/workflows/test_suite.yml/badge.svg)](https://github.com/david-engelmann/atproto/actions/workflows/test_suite.yml)

Resolve identities, read and write repositories, follow the firehose, and call AppView, Ozone, and hosted Bluesky services (chat, video, Jetstream). XRPC, CID/CAR/MST, lexicons, and OAuth/DPoP are in the library.

Install with `opam update && opam install atproto`. The current release is **2.2.0**. If opam still offers an older version, pin the tag: `opam pin add atproto git+https://github.com/david-engelmann/atproto.git#2.2.0`. See [CHANGELOG.md](CHANGELOG.md).

This is a **client**. It does not host a PDS, chat service, video transcoder, Tap, SMS gateway, or push backend. See [Client only](#client-only).

## Quick start

### Try it offline

No account, API key, or network calls. You need [opam](https://opam.ocaml.org/doc/Install.html) with OCaml 4.14 or 5.1 to 5.3, and libzstd (see [Install](#install)).

```shell
git clone https://github.com/david-engelmann/atproto.git && cd atproto
opam install . --deps-only
dune exec -- examples/hello.exe
```

The first `opam install` compiles the dependencies, which takes about three minutes on a GitHub runner. After that, the example builds and runs in seconds. [`hello.ml`](examples/hello.ml) finds the links and hashtags in a text, builds the post record, and computes its CID:

```text
facet  "https://ocaml.org"
facet  "#atproto"
cid    bafyreiha6ln7n2w5zna5jaba6xwl6kmdsuyhz23j2j6fp53dg5e4na2pga
uri    at://did:plc:alice22222222222222222222/app.bsky.feed.post/3n5ayvfg62222
```

[`spaces_client.ml`](examples/spaces_client.ml) does the same for the experimental [Spaces](https://david-engelmann.github.io/atproto/atproto/spaces.html) client. It verifies a record from another member's PDS, refuses a forged one, and syncs from a notification, all against canned replies:

```shell
dune exec -- examples/spaces_client.exe
```

### Call the network

This run needs the public network and no `ATP_AUTH`. `Identity.resolve_handle` asks the entryway (`ATP_HOST`, default `bsky.social`) for a DID. `Identity.resolve` then reads that DID document for the handle and the PDS. `ATP_PUBLIC` only gates live tests, so you don't need it here.

```shell
opam update && opam install atproto
```

```ocaml
open Atproto.Identity

let did = (Identity.resolve_handle "jay.bsky.team").did
let r = Identity.resolve did
```

Each `Atproto.X` holds a module `X`, so `open Atproto.Identity` brings `Identity` into scope; with only `open Atproto`, write `Identity.Identity.resolve_handle`.

`examples/quickstart.ml` is this flow as an executable. From a clone with the dependencies installed:

```shell
dune exec -- examples/quickstart.exe
```

Output captured on Linux (OCaml 5.3.0) on 2026-12-03:

```text
jay.bsky.team -> did:plc:oky5czdrnfjpqslsw2a5iclo
handle jay.bsky.team
pds    https://morel.us-east.host.bsky.network
```

The DID is stable. The PDS host depends on where the account lives today, so yours may differ on a later run.

Two more public runs, `dune exec -- examples/did_document.exe` and `dune exec -- examples/public_repo.exe`, were captured on the same day:

```text
id        did:plc:oky5czdrnfjpqslsw2a5iclo
alias     at://jay.bsky.team
key       did:plc:oky5czdrnfjpqslsw2a5iclo#atproto (Multikey)
service   #atproto_pds https://morel.us-east.host.bsky.network
```

```text
pds    morel.us-east.host.bsky.network
handle jay.bsky.team
did    did:plc:oky5czdrnfjpqslsw2a5iclo
handleIsCorrect true
has app.bsky.actor.profile true
profile records listed 1
record at://did:plc:oky5czdrnfjpqslsw2a5iclo/app.bsky.actor.profile/self
type   app.bsky.actor.profile
```

`public_repo` sends its repo calls to the account's PDS, which works wherever the account is hosted. Without `~host`, sessionless repo reads go to the entryway (`ATP_HOST`, default `bsky.social`).

A call that fails at the host raises `Atproto.Error.Error.Xrpc_error (status, { error; message })`, for example `Xrpc_error (401, { error = "ExpiredToken"; _ })`.

For writing (sign in, post, reply, like, follow, images), see the [Cookbook](https://david-engelmann.github.io/atproto/atproto/cookbook.html).

Search needs a session. On 2026-12-03 an unauthenticated `Feed.search_posts` call to `public.api.bsky.app` returned HTTP 403, so it is not part of the no-auth run above.

## Install

The published package is [atproto on opam](https://opam.ocaml.org/packages/atproto/).
Requires OCaml **>= 4.14.1 and < 5.4** (CI: **4.14.1** and **5.3.0**). Jane Street `core` / `async` / `ppx_jane` are **>= v0.16.0 and < v0.18~** (v0.16 on 4.14, v0.17 on 5.1 to 5.3). Public Jane Street v0.17 does not support OCaml 5.4+; 5.0 is untested. CI builds and tests on Linux (Ubuntu 22.04) and macOS (Apple silicon). Jetstream dict-zstd needs system **libzstd** (Debian/Ubuntu `libzstd-dev`, macOS Homebrew `zstd`); opam 2.1 and later offers to install it. macOS needs **2.2.0** or later; earlier releases install on Linux only.

From a local clone, or an unreleased tip:

```shell
opam pin add atproto .
# or from GitHub:
# opam pin add atproto git+https://github.com/david-engelmann/atproto.git
# or install build/test deps without pinning a release
opam install . --deps-only --with-test
dune build -p atproto
```

In a dependent `dune` stanza:

```lisp
(libraries atproto)
```

`opam install atproto`, `opam pin`, and `opam install .` run `dune build -p atproto` and install the public `atproto` library. Release notes: [CHANGELOG.md](CHANGELOG.md). Official lexicon pins are under [Client only](#client-only).

## Documentation

Browse APIs on the [odoc package page](https://david-engelmann.github.io/atproto/atproto/). This README is install, env, and examples. The Pages root (`https://david-engelmann.github.io/atproto/`) redirects there.

| Resource | Where |
| --- | --- |
| opam package | https://opam.ocaml.org/packages/atproto/ |
| API reference | https://david-engelmann.github.io/atproto/atproto/ (`dune build @doc` / `make doc`) |
| Cookbook (sign in, post, reply, like, follow, images, feeds, errors) | https://david-engelmann.github.io/atproto/atproto/cookbook.html ([doc/cookbook.mld](doc/cookbook.mld)) |
| Spaces guide | https://david-engelmann.github.io/atproto/atproto/spaces.html ([doc/spaces.mld](doc/spaces.mld)) |
| Write-up (problem, mechanism, measured results) | [docs/WRITEUP.md](docs/WRITEUP.md) |
| Release notes | [CHANGELOG.md](CHANGELOG.md) |
| License | [LICENSE](LICENSE) |
| Issues | https://github.com/david-engelmann/atproto/issues |
| Security | [.github/SECURITY.md](.github/SECURITY.md) |
| Contributing | [.github/CONTRIBUTING.md](.github/CONTRIBUTING.md) |
| For agents | [AGENTS.md](AGENTS.md) |

Pushes to `main` deploy odoc with GitHub Actions Pages. Pull requests also upload the `odoc-html` artifact.

## Library map

| Area | Modules | Purpose |
| --- | --- | --- |
| Session | `Auth`, `Session`, `Server` | App-password sessions, app passwords, invites, email, `getServiceAuth` |
| Identity | `Identity`, `Did_plc`, `Did_web`, `Did_key` | Handle / DID resolve, PLC directory, `did:web` / `did:key` |
| AppView | `Actor`, `Feed`, `Graph`, `Bookmark`, `Labeler`, `Unspecced` | Profiles, timelines, search, graphs, bookmarks, public labelers |
| Records | `Repo`, `Records`, `Embed`, `Facet` | create/put/delete/applyWrites and typed post/like/follow/… builders |
| Sync | `Sync`, `Repo_sync`, `Mst`, `Cid`, `Car`, `Dag_cbor` | Repo CAR, MST, CID; indexer / backfill toolkit (**not** a hosted Tap) |
| Firehose | `Firehose`, `Websocket`, `Jetstream` | `subscribeRepos` and Jetstream live tail / archive HTTP |
| OAuth | `Oauth`, `Oauth_scope` | PKCE, DPoP, public HTTPS client-metadata, browser login |
| Chat | `Chat` | Hosted `chat.bsky.*` client (`api.bsky.chat`). No OSS chat backend |
| Video | `Video` | Hosted `app.bsky.video.*` client (`video.bsky.app`). No transcoder |
| Ozone | `Ozone` | `tools.ozone.*` moderation client (PDS `atproto-proxy` or service-auth) |
| Notifications | `Notification` | List, prefs, activity subscriptions, `registerPush` (caller gateway) |
| Contacts | `Contact` | Hosted phone-verified contacts. No SMS gateway |
| Labels | `Label` | `queryLabels` / `subscribeLabels` and label-value definitions |
| Lexicon | `Lexicon` | Parse lexicon-1 JSON, validate, `to_ocaml` codegen |
| Syntax | `At_uri`, `Tid`, `Syntax`, `Error`, `Xrpc` | `at://`, TIDs, identifier validators, XRPC errors / headers |
| Other clients | `Admin`, `Temp`, `Moderation`, `Draft`, `Ageassurance` | Admin, temp, user reports, drafts, age assurance |
| Records (other) | `Site`, `Germnetwork` | `site.standard.*` and `com.germnetwork.declaration` builders |
| HTTP | `Client`, `Http_client`, `App` | Shared XRPC GET/POST; HTTP/2 TLS for public HTTPS |
| Spaces (experimental) | `Space_xrpc`, `Space_credential`, `Space_mac`, `Space_sync`, `Space_commit`, `Lt_hash`, `At_uri.Space`, `Oauth_scope.Space` | Permissioned data as merged in [atproto#6031](https://github.com/bluesky-social/atproto/pull/6031): spaces XRPC, space credentials, MAC-verified reads, STAR sync, `space:` scopes |
| Encodings | `Star`, `Structured_field` | DASL STAR archives; RFC 9651 structured fields |

Functions are in [odoc](https://david-engelmann.github.io/atproto/atproto/). What shipped when is in the [CHANGELOG](CHANGELOG.md).

## Related

- [atproto.com](https://atproto.com) for the protocol specifications.
- [bluesky-social/atproto](https://github.com/bluesky-social/atproto) for the reference TypeScript implementation and the lexicons pinned here.

## Environment

Create a `.env` (see `sample.env`) when you need a session or a non-default host.

| Variable | Purpose |
| --- | --- |
| `ATP_AUTH` | `EmailAddress:AppPassword`, use an [App Password](https://bsky.app/settings/app-passwords) |
| `ATP_HOST` | PDS / entryway host **without** a scheme (`bsky.social`; `localhost:2583` locally) |
| `ATP_SCHEME` | `https` (default) or `http` for a local stack without TLS |
| `ATP_HTTP_TIMEOUT` | Seconds an XRPC request may take before `Cohttp_client.Timeout`. Unset means no limit. In code: `Cohttp_client.timeout := Some 30.` |
| `ATP_PUBLIC` | Set `1` / `true` / `yes` / `on` to run unauthenticated public-network tests. Leave unset so `with-test` stays offline. |

Optional hosts (all without a scheme): `ATP_APPVIEW_HOST` (default `public.api.bsky.app`), `ATP_APPVIEW_DID` (default `did:web:api.bsky.app`), `ATP_OZONE_HOST` (default `localhost:2587`) / `ATP_OZONE_DID`, `ATP_CHAT_HOST` / `ATP_CHAT_DID`, `ATP_VIDEO_HOST`. Local extras: `ATP_AUTH_BOB`, `ATP_AUTH_OZONE`, `PLC_ORIGIN`, `BASE_ENDPOINT` (default `xrpc`). `sample.env` has the full list.

Session creation, repo writes, graph mutes, bookmarks, chat, ozone, and most feed helpers need `ATP_AUTH`. Chat calls need a DM-capable session: OAuth `transition:chat.bsky` or `include:chat.bsky.authFullChatClient`, or a privileged app-password. `ATP_CHAT=1` is a live-test opt-in (also implied when the session JWT already has a chat grant). Public identity (`ATP_HOST` / `bsky.social`), DID PLC, firehose subscribe, AppView reads (`public.api.bsky.app`), and most `com.atproto.sync.*` reads do **not** need auth. Those live tests skip unless `ATP_PUBLIC` is set.

Other live flags (unset in CI): `ATP_PUBLIC`, `ATP_CHAT`, `ATP_PHONE` / `ATP_PHONE_NUMBER`, `ATP_PUSH` / `ATP_PUSH_DID` / `ATP_PUSH_TOKEN` / `ATP_PUSH_APP_ID` / `ATP_PUSH_PLATFORM`, `JETSTREAM_API_KEY` (alias `JETSTREAM_ARCHIVE_TOKEN`). Local TestNetwork: `ATP_LOCAL_PDS=1` or `ATP_HOST` on localhost selects those tests; `ATP_REQUIRE_LOCAL_PDS=1` makes a down stack fail instead of skip. Spaces interop: `ATP_SPACE_LOCAL=1` (from `scripts/local-spaces.sh env`); `ATP_REQUIRE_SPACE_LOCAL=1` likewise.

## Client only

| In this library | Not in this library |
| --- | --- |
| XRPC client, identity, repo, sync, firehose, OAuth/DPoP, lexicon codegen | A PDS, relay, or AppView |
| Clients for hosted chat, video, contacts, and Jetstream | The chat service, a video transcoder, an SMS gateway, push delivery |
| Indexer toolkit (`Repo_sync`) | A hosted Tap |

Clients for Bluesky-hosted chat, video, contacts, push, and Jetstream. This repo does not run those services. Browse the modules on [odoc](https://david-engelmann.github.io/atproto/atproto/). Offline examples are under `examples/`.

- **OAuth.** You host `client-metadata.json` and the redirect. The library builds the document and drives authorize → code → token. Authed AppView / Ozone / chat use `Oauth.get_service_auth`, not the DPoP access token. **DPoP cannot be proxied.** See `examples/oauth_https_metadata.ml`.
- **Chat.** `Oauth.default_scope` is not enough. Use `Oauth.default_chat_scope` (`transition:chat.bsky`) or `Oauth_scope.full_chat_client_scope`. Privileged app-passwords carry a chat grant; regular ones do not. Password path goes through the PDS with `atproto-proxy`; OAuth path calls `api.bsky.chat` with service-auth. `@atproto/dev-env` does not start a chat service. See `examples/chat_production.ml`.
- **Video.** For uploads, the service-auth audience is `did:web:<pds-host>` (`Video.pds_audience`). Only `Video.get_upload_limits` uses the video service's own DID, and it mints that token itself. Embed the job **blob ref**, not the HLS playlist. No local transcoder. See `examples/video_production.ml`.
- **Indexer.** `Repo_sync` backfills and applies the firehose. It is not a Tap host. See `examples/repo_sync_indexer.ml`.
- **Jetstream.** Live `subscribe` is unauthenticated. Archive HTTP needs an operator `JETSTREAM_API_KEY` from [bsky.network/account](https://bsky.network/account). `require_archive_token` raises if the key is missing, before any HTTP. See `examples/jetstream_archive.ml`.
- **SMS / push.** Hosted Bluesky SMS (`ATP_PHONE=1` and an E.164 number you own). `Notification.register_push` takes a caller gateway. Official Bluesky push is closed to the official app. See `examples/contacts_production.ml`.
- **Spaces.** Start with the [Spaces guide](https://david-engelmann.github.io/atproto/atproto/spaces.html) and `examples/spaces_tour.ml`. `Space_xrpc` is a client for permissioned data as merged in [atproto#6031](https://github.com/bluesky-social/atproto/pull/6031) (proposal [0016](https://github.com/bluesky-social/proposals/blob/main/0016-permissioned-data/README.md)). Space management, writes, and your own repo go through your PDS session (`open_client`). Other members' repos and the writer set go through a space credential from the space host (`authorizeSpaceSync`): each request is signed, and records, commits, and repo snapshots are checked against the author's MAC (`listRecords` carries no MAC upstream). Spaces support is **experimental** and follows upstream changes. This repo does not run a space host. Unit tests are offline (upstream vectors plus an in-process fake host). `make test-spaces` and the CI `local-spaces` job also run the client against the official TypeScript PDS as space host (two PDSes and PLC from `@atproto/dev-env`): cross-PDS credentials, MAC-verified reads, incremental sync, writer sets, blobs, and access control. CI also runs `examples/spaces_tour.ml` against that network.

Official lexicons are pinned in `lexicons/official-nsids.json`: `com.atproto` and `tools.ozone` at bluesky-social/atproto [`ba4721bc`](https://github.com/bluesky-social/atproto/commit/ba4721bc410c3c3c9aba906497a3b24ba4f135d6), and `app.bsky`, `chat.bsky`, and `network.bsky` at bluesky-social/bsky [`c9ff1a86`](https://github.com/bluesky-social/bsky/commit/c9ff1a861d434533fc049c7df13d66716aed3d9c), where upstream now keeps them. CI `@lexicon-coverage` fails if a pinned public client NSID lacks a helper (or an explicit skip), and the `lexicon-pin` workflow keeps an issue open while either repo is ahead of its pin. That gate is not `dune runtest` / opam `with-test`. Hosted-only *servers* are not skip reasons.

## Development

```shell
opam install . --deps-only --with-test
dune build
dune runtest
```

`dune build` typechecks `examples/offline.ml` (no network). Default `dune runtest` / opam `with-test` stay offline (`ATP_PUBLIC` unset). Credentialed tests need a real `ATP_AUTH`. Local TestNetwork and the rest of the toolchain are in [.github/CONTRIBUTING.md](.github/CONTRIBUTING.md).

## Examples

Examples under `examples/`. `dune build` typechecks them. None of them start a hosted service.

| File | Demo |
| --- | --- |
| [`examples/hello.ml`](examples/hello.ml) | Offline: find links and hashtags in a text, build a post record, compute its CID and `at://` URI |
| [`examples/quickstart.ml`](examples/quickstart.ml) | Public network: resolve a handle (entryway), then read its DID document for the handle and PDS; no `ATP_AUTH` |
| [`examples/did_document.ml`](examples/did_document.ml) | Public network: read a `did:plc` document from the PLC directory and print the handle claim, signing key, and PDS |
| [`examples/public_repo.ml`](examples/public_repo.ml) | Public network: resolve a handle to its PDS, then describe the repo, list a collection, and read one record with no session |
| [`examples/cookbook.ml`](examples/cookbook.ml) | Local TestNetwork: sign in, post with detected links/hashtags/mentions, reply, like, follow, image post, author feed, error handling, delete; Jetstream tail with `ATP_PUBLIC=1` |
| [`examples/offline.ml`](examples/offline.ml) | Typechecks the public API with no network |
| [`examples/oauth_https_metadata.ml`](examples/oauth_https_metadata.ml) | HTTPS `client-metadata.json` + browser login (you still host the document) |
| [`examples/client-metadata.json`](examples/client-metadata.json) | Sample public HTTPS OAuth client-metadata document (you still host it) |
| [`examples/chat_production.ml`](examples/chat_production.ml) | Hosted `chat.bsky.*` on `api.bsky.chat` (no OSS chat backend) |
| [`examples/video_production.ml`](examples/video_production.ml) | Hosted `app.bsky.video.*` on `video.bsky.app` (no transcoder) |
| [`examples/repo_sync_indexer.ml`](examples/repo_sync_indexer.ml) | Indexer / backfill via `Repo_sync` (not a Tap host) |
| [`examples/jetstream_archive.ml`](examples/jetstream_archive.ml) | Jetstream archive HTTP with an operator-supplied key |
| [`examples/contacts_production.ml`](examples/contacts_production.ml) | Hosted phone / contacts / push clients (no SMS or APNs/FCM) |
| [`examples/spaces_client.ml`](examples/spaces_client.ml) | Spaces client, offline with canned replies: `space:` scope, MAC-verified read, a refused forgery, key rotation, sync from a notification (no space host) |
| [`examples/spaces_tour.ml`](examples/spaces_tour.ml) | A space end to end against the official PDS as space host (`scripts/local-spaces.sh`): members across two PDSes, MAC-verified reads, sync, access control |
