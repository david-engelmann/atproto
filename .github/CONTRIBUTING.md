# Contributing

Pull requests are welcome. Package version on this tree is **2.2.1**.
Install with `opam update` and `opam install atproto`.
Contributors may pin a local clone or the GitHub tip (see
[README.md](../README.md)). Product docs are in
[README.md](../README.md) and
https://david-engelmann.github.io/atproto/atproto/.

## Toolchain

- OCaml **>= 4.14.1**. CI `build` tests **4.14.1**, **5.3.0** and
  **5.5.2**.
- ocamlformat **0.25.1** (see `.ocamlformat`). That release needs
  OCaml `< 5.2`, so `lint-fmt` stays on **4.14.1**. `lint-fmt` must
  stay green. A 0.27+ bump (and reformat) is a later hop.

- System libzstd (opam `zstd` / Jetstream dict-zstd):
  Ubuntu/Debian `libzstd-dev`, macOS Homebrew `zstd` (headers ship
  with the formula). Required, not optional.
- Package-style build (what `opam install` / a dependent sees):
  `dune build -p atproto` and `dune runtest -p atproto` (unit tests;
  offline unless `ATP_PUBLIC=1`). Official NSID coverage is `dune
  build @lexicon-coverage` (CI-only; not `@runtest` / opam
  `with-test`).

Do not hand-edit `atproto.opam`; it is generated from `dune-project`.
`dune-project` keeps `(version ...)`. The generated in-repo opam file
includes `version:`. When submitting to ocaml/opam-repository, omit
that redundant `version:` field (`opam lint`).
odoc HTML is a CI artifact (`odoc-html`) on pull requests. On push to
`main`, TestSuite deploys `_build/default/_doc/_html` with GitHub
Actions Pages. GitHub Pages is enabled (Settings → Pages → Source:
GitHub Actions). The live site is
https://david-engelmann.github.io/atproto/; that root redirects to
https://david-engelmann.github.io/atproto/atproto/ (`doc/index.mld`).
`dune-project` `documentation` points at the site root. Build odoc
locally with `make doc` (`dune build @doc`, then
`doc/odoc-root-redirect.sh`).

## Checks

CI jobs: `build`, `lint-doc`, `lint-fmt`, `lint-opam`, `local-pds`,
`local-spaces`. The `macOS` workflow builds and tests on a Mac. It is
separate, and merge-when-green does not wait for it, because GitHub
cancels Mac jobs when no Mac is free. Read its log when it fails.
Public-internet hops are the optional **PublicLive** workflow
(`workflow_dispatch`, `ATP_PUBLIC=1`); they are not a required
TestSuite / merge-when-green check.

On push to `main` (and on the TestSuite run merge-when-green
dispatches after it merges, because its merges do not trigger push
workflows), `deploy-pages` publishes odoc HTML to
https://david-engelmann.github.io/atproto/ (root redirects to
`/atproto/`).

Open, non-draft pull requests that target `main` from this repository
(or Dependabot) may be **squash-merged automatically** by
`.github/workflows/merge-when-green.yml` once CI is green; the head
branch is deleted. Docs-only diffs (`CHANGELOG` / `README` / `doc/**` /
`*.md` / `.github` markdown, issue templates, `CODEOWNERS`,
`dependabot.yml`) merge after `lint-fmt` and `lint-doc` succeed.
`.github/scripts/**`, workflow YAML, and other `.github` files wait for
full TestSuite. Other PRs wait for TestSuite `build`, `local-pds`,
`local-spaces`, and `lint-*`. Forks, drafts, and failing checks are never merged.
Upstream lexicon drift does not fail or block a PR (see
[Lexicon coverage](#lexicon-coverage)); pin bumps are separate PRs.
Stacked PRs that are only behind `main` get an update-branch after a
merge. "Allow auto-merge" in repo settings is optional — the workflow
merges on green itself. Branch protection asks for a code owner's
review, so a green Dependabot PR waits for the owner to approve and
merge it; the workflow leaves a notice and does not fail.

## Local TestNetwork

`make test-pds` starts official
[`@atproto/dev-env`](https://www.npmjs.com/package/@atproto/dev-env)
(the version pinned in `docker/dev-env/package.json`; it needs Docker
for Postgres and Redis, and Node `>= 24`):
PLC (`:2582`), PDS (`:2583`), AppView (`:2584`), Ozone (`:2587`).
Chat, video, Tap, SMS, and push are not in that stack — do not stub
them.

```shell
make test-pds

# or step by step
./scripts/local-atproto.sh up
./scripts/local-atproto.sh account
eval "$(./scripts/local-atproto.sh env)"
export ATP_REQUIRE_LOCAL_PDS=1
dune exec -- test/test_local_pds.exe
dune exec -- examples/cookbook.exe   # the Cookbook's recipes, as CI runs them
./scripts/local-atproto.sh down
```

Point the client at the stack with `ATP_SCHEME=http`,
`ATP_HOST=localhost:2583`, `ATP_APPVIEW_HOST=localhost:2584`,
`ATP_OZONE_HOST=localhost:2587`, `ATP_AUTH=alice.test:hunter2`.
Mock accounts come from official `generateMockSetup` (`alice.test` /
`bob.test` / ozone admin `admin-mod.test`).

`ATP_LOCAL_PDS=1` or `ATP_HOST` on localhost selects those tests
(`scripts/local-atproto.sh env` exports `ATP_LOCAL_PDS=1`). If the
stack is down they skip, unless `ATP_REQUIRE_LOCAL_PDS=1` (CI and
`scripts/local-atproto.sh env`), in which case a down stack or failed
protocol call fails the test. If the network is up, a failed protocol
call **fails the test**.

OAuth against this TestNetwork (loopback metadata, PAR, DPoP,
service-auth) lives in `test/test_local_oauth.ml`. Do not invent a
CSRF token. Authenticated AppView / Ozone reject a DPoP access token
and a `createSession` `at+jwt` — mint service-auth instead. DPoP
cannot be proxied.

## Spaces interop

`make test-spaces` runs `test/test_space_live.ml` against the official
TypeScript PDS as space host (atproto#6031): `scripts/local-spaces.sh`
starts `@atproto/dev-env`'s multi-PDS network (pinned in
`docker/space-env/package.json`): PLC (`:2582`), pds1 (`:2583`, with
`alice.test` / `carol.test`), pds2 (`bob.test2`), and a lexicon
authority that publishes the `com.example.group` space type. It needs
Node `^22.22.3` or `>= 24.11`, and no Postgres or Redis.

```shell
make test-spaces

# or step by step
./scripts/local-spaces.sh up
eval "$(./scripts/local-spaces.sh env)"
dune exec -- test/test_space_live.exe
dune exec -- examples/spaces_tour.exe   # the Spaces guide's tour, as CI runs it
./scripts/local-spaces.sh down
```

Without a suitable Node, `SPACE_ENV_DOCKER=1 ./scripts/local-spaces.sh
up` runs the network in a `node:24` container named
`atproto-space-env`; run the tests in a container that shares its
network (`docker run --network container:atproto-space-env ...`) so
`localhost` matches the DID documents. The tests skip unless
`ATP_SPACE_LOCAL=1`; `ATP_REQUIRE_SPACE_LOCAL=1` (set by `env` and CI)
makes an unreachable network fail.

CI installs Ubuntu `libzstd-dev` before every OCaml job; install
that or Homebrew `zstd` before the commands below.

```shell
opam install . --deps-only --with-test
# formatter is not a package dep (0.25.1 needs OCaml < 5.2)
opam install ocamlformat.0.25.1
dune build -p atproto
dune runtest -p atproto
dune build @lexicon-coverage
opam lint atproto.opam
```

`dune build` also typechecks `examples/offline.ml` against the public API.

## Lexicon coverage

Upstream keeps the canonical lexicons in two repositories:
bluesky-social/atproto (`com.atproto`, `tools.ozone`) and
bluesky-social/bsky (`app.bsky`, `chat.bsky`, `network.bsky`). Both
are pinned in `lexicons/official-nsids.json`: atproto
[`ba4721bc41`](https://github.com/bluesky-social/atproto/commit/ba4721bc410c3c3c9aba906497a3b24ba4f135d6)
and bsky
[`c9ff1a861d`](https://github.com/bluesky-social/bsky/commit/c9ff1a861d434533fc049c7df13d66716aed3d9c).
`scripts/gen-official-nsids.py ATPROTO_SHA BSKY_SHA` rebuilds the
manifest.

Upstream changes its lexicons most weeks. That does not make a commit
here wrong, so drift is tracked instead of failing CI: on weekdays the
`lexicon-pin` workflow runs `.github/scripts/lexicon-drift.sh` (you can
too), keeps one "Lexicon pin drift" issue open with the changed files
while a pin is behind, and closes it once both are current. The
workflow fails only when the check itself breaks. A bump is one PR that
regenerates the manifest, binds what changed, and updates the pins
quoted in the docs.

What does fail CI is TestSuite's
`@lexicon-coverage` (`test_lexicon_coverage`): a pinned public client
NSID without a helper, record builder, bundled permission-set, or
an explicit one-line skip. opam `with-test` / `@runtest` run unit
tests only; the coverage gate is CI-only.

Six NSIDs are skipped in `lexicons/coverage-skips.json`: the
deprecated `com.atproto.temp.fetchLabels`,
`com.atproto.sync.getCheckout`, `com.atproto.sync.getHead`, and
`com.atproto.sync.notifyOfUpdate`, and
`network.bsky.jetstream.importTimestamps` / `getImportStatus`, which
are still published but were removed from the Jetstream server.
Hosted-only servers (no OSS chat backend, no video transcoder, no Tap
host, no SMS gateway, no APNs/FCM push backend) are not skip reasons.
