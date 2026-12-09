# atproto: a typed OCaml client for the AT Protocol

This write-up explains why the library exists, how it works, and what was measured. Every number below came from a command listed in the reproduce section. Nothing here is estimated.

## Problem

The AT Protocol is the open protocol behind Bluesky. A client has to do several unrelated jobs before it can read one post. It resolves a handle to a DID, fetches the DID document to find the user's PDS, and talks XRPC to that PDS. Repository data comes back as content-addressed blocks (CID, CAR, MST), and logins use OAuth with DPoP. Most client code treats these as untyped JSON over HTTP, so a wrong field name or a missing step shows up at run time.

## Why it matters now

Accounts are portable between hosts, so a client cannot hard-code one server. It has to resolve identity first and then call the host the DID document names. Hosts also differ in what they serve: the public AppView answers feed and profile queries but not repo reads, and the entryway answers repo reads but not every AppView query. The finding below shows what that cost this client before 2.0.0.

## Mechanism

The library implements the protocol pieces in OCaml and gives each one a typed interface.

- Identity: `Identity.resolve_handle` asks the entryway for a DID. `Did_plc.resolve` reads the DID document from the PLC directory. `Identity.resolve` returns the DID, the handle, and the PDS.
- Repositories: `Repo.describe_repo_parsed`, `Repo.list_records_parsed`, and `Repo.get_record_parsed` read a public repo without a session and return records, not raw JSON.
- Protocol data: `Cid`, `Car`, `Mst`, and `Dag_cbor` decode and check repository blocks. `Lexicon` parses lexicon JSON and can generate OCaml.
- Auth and hosted services: `Oauth` covers PKCE and DPoP. Other modules wrap AppView, Ozone, chat, video, and Jetstream.

The package does not host a PDS, chat service, or video transcoder. See the scope table in the [README](../README.md#client-only).

## Measured results

All runs used OCaml 5.3.0 in an `ocaml/opam` Ubuntu 22.04 Docker image (arm64) on a laptop on a home network, on 2026-12-09, at the 2.0.0 release candidate.

| Measurement | Result |
| --- | --- |
| Source size | 70 `.ml` files under `src/`, 37153 lines |
| Offline test suite, `dune runtest -p atproto` | 72 test executables report `Ran:` lines, which sum to 802 test cases, exit 0 |
| `examples/quickstart.exe`, 10 runs, whole process wall time | min 201 ms, median 226 ms, max 249 ms |
| `examples/did_document.exe`, 10 runs | min 218 ms, median 233 ms, max 255 ms |
| `examples/public_repo.exe`, 10 runs | min 446 ms, median 471.5 ms, max 612 ms |

The timings include process start and several network round trips each, so they measure the examples end to end, not the library alone. The same loop on 2026-12-03 on a slower network gave medians near 2 seconds, so treat the figures as a rough scale, not as a benchmark.

### A finding from the public-network runs

On 2026-12-03, `Repo.describe_repo_parsed` for `jay.bsky.team` without `~host` returned `MethodNotImplemented`, and `Repo.list_records_parsed` returned no records, while the same calls against the account's PDS worked. Two library behaviors combined:

- Without a session, every call went to the public AppView (`public.api.bsky.app`), which answers `describeRepo` and `listRecords` with HTTP 501.
- The XRPC helpers ignored the HTTP status, so the 501 error body was parsed as an empty result instead of failing.

2.0.0 fixes both. Sessionless `com.atproto.repo`, `server`, `temp`, and `identity` calls go to the entryway (`ATP_HOST`, default `bsky.social`), which serves them, and any HTTP status of 400 or above raises `Error.Error.Xrpc_error`. `examples/public_repo.ml` still calls the account's PDS, the portable approach.

On the same day an unauthenticated `Feed.search_posts` call to `public.api.bsky.app` returned HTTP 403, so the quick start does not use it. In 2.0.0 that call raises `Xrpc_error (403, ...)`.

## Reproduce

Linux is required because the `zstandard` dependency is Linux-only. From a clone of this repository with libzstd installed:

```shell
opam install . --deps-only --with-test
dune build -p atproto
dune runtest -p atproto 2>&1 | grep "Ran:" | awk '{n+=$2; f+=1} END {print f, "executables,", n, "tests"}'
find src -name '*.ml' | wc -l
find src -name '*.ml' | xargs cat | wc -l
```

Run the three examples and read their output:

```shell
dune build ./examples/quickstart.exe ./examples/did_document.exe ./examples/public_repo.exe
dune exec -- examples/quickstart.exe
dune exec -- examples/did_document.exe
dune exec -- examples/public_repo.exe
```

Time one example ten times, sorted, from the repository root:

```shell
for i in $(seq 1 10); do s=$(date +%s%N); ./_build/default/examples/public_repo.exe > /dev/null; echo $(( ($(date +%s%N) - s) / 1000000 )); done | sort -n
```

Show which host serves repo reads with `curl`:

```shell
curl -s -o /dev/null -w "%{http_code}\n" "https://public.api.bsky.app/xrpc/com.atproto.repo.describeRepo?repo=jay.bsky.team"
curl -s -o /dev/null -w "%{http_code}\n" "https://bsky.social/xrpc/com.atproto.repo.describeRepo?repo=jay.bsky.team"
```

The first prints 501 and the second 200. The account and its PDS can change over time, so re-run `examples/did_document.exe` to find the current host.
