# Agents

This repository is an OCaml **client and protocol library** for the [AT Protocol](https://atproto.com). Read [README.md](README.md) first; module HTML is at https://david-engelmann.github.io/atproto/atproto/.

## Install and call

- Package: `atproto`. Dune: `(libraries atproto)`.
- Install **2.0.0** with `opam update && opam install atproto` (if `opam info atproto` does not list 2.0.0 yet: `opam pin add atproto git+https://github.com/david-engelmann/atproto.git#2.0.0`). Pin the GitHub repo or a local clone for an unreleased tip.
- OCaml `>= 4.14.1` and `< 5.4`. System **libzstd** is required (Jetstream dict-zstd).
- Public live tests skip unless `ATP_PUBLIC=1`. Default `opam install -t` / `@runtest` is offline. Credential hops stay on `ATP_AUTH`. Local TestNetwork: `ATP_LOCAL_PDS=1` or `ATP_HOST` on localhost selects those tests; `ATP_REQUIRE_LOCAL_PDS=1` makes a down stack fail instead of skip.
- Public, unauthenticated starting point (needs the **public network**; `ATP_PUBLIC` only gates *tests*, not this example):

```ocaml
open Atproto.Identity
open Atproto.Feed

let did = (Identity.resolve_handle "jay.bsky.team").did
let feed = Feed.get_author_feed_page ~actor:did ~limit:5 ()
```

Each `Atproto.X` holds a module `X`; open `Atproto.X` to use `X.f`.
XRPC errors raise `Atproto.Error.Error.Xrpc_error (status, { error; message })`.
Unauthenticated `Feed.search_posts` gets HTTP 403 from the public AppView;
search needs a session.

## Client only

Do not invent or stub hosted products. Do not claim public-network
tests run in default `with-test` (they need `ATP_PUBLIC=1`). This
package does **not** provide:

- a PDS, OSS chat backend, video transcoder, Tap host, SMS gateway, or APNs/FCM
- a Jetstream archive API key (operator supplies `JETSTREAM_API_KEY`)
- a space host

`Chat`, `Video`, `Contact`, `Notification.register_push`, and `Repo_sync` are **clients** (or an indexer toolkit). OAuth still requires the application to host `client-metadata.json`.

`Lt_hash`, `At_uri.Space`, `Space_commit`, `Space_credential`, `Space_mac`, `Space_xrpc`, `Space_sync`, and `Oauth_scope.Space` are **experimental** clients for permissioned data as merged in [bluesky-social/atproto#6031](https://github.com/bluesky-social/atproto/pull/6031) (proposal [0016](https://github.com/bluesky-social/proposals/blob/main/0016-permissioned-data/README.md)). Their wire formats are checked against that commit's vectors, and the spaces NSIDs are part of the official pin. Space unit tests are offline (in-process fake host). `test/test_space_live.ml` runs against the official PDS as space host from `scripts/local-spaces.sh` (`make test-spaces`, CI `local-spaces`) and skips unless `ATP_SPACE_LOCAL=1`.

Official lexicons are pinned in `lexicons/official-nsids.json`: bluesky-social/atproto at `ba4721bc` (`com.atproto`, `tools.ozone`) and bluesky-social/bsky at `cfaf2d9b` (`app.bsky`, `chat.bsky`, `network.bsky`). Do not bump those pins in a docs change.

## Where to look

| Question | Source |
| --- | --- |
| What to install / first call | [README.md](README.md) |
| What each module is for | README library map + [odoc](https://david-engelmann.github.io/atproto/atproto/) |
| Everyday tasks (post, reply, like, follow, images) | [Cookbook](https://david-engelmann.github.io/atproto/atproto/cookbook.html) (`doc/cookbook.mld`), `examples/cookbook.ml` |
| How to use Spaces | [Spaces guide](https://david-engelmann.github.io/atproto/atproto/spaces.html) (`doc/spaces.mld`), `examples/spaces_tour.ml` |
| What shipped when | [CHANGELOG.md](CHANGELOG.md) |
| How to contribute / local TestNetwork | [.github/CONTRIBUTING.md](.github/CONTRIBUTING.md) |
| Env names | `sample.env` |

Prefer those documents over CI logs, helper-name dumps, or reconstructing the API from pull-request titles.
