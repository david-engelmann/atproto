# atproto: a typed OCaml client for the AT Protocol

This write-up explains why the library exists, how it works, and what was measured. Every number below came from a command listed in the reproduce section. Nothing here is estimated.

## Problem

The AT Protocol is the open protocol behind Bluesky. A client has to do several unrelated jobs before it can read one post. It resolves a handle to a DID, fetches the DID document to find the user's PDS, and talks XRPC to that PDS. Repository data comes back as content-addressed blocks (CID, CAR, MST), and logins use OAuth with DPoP. Most client code treats these as untyped JSON over HTTP, so a wrong field name or a missing step shows up at run time.

## Why it matters now

Accounts are portable between hosts, so a client cannot hard-code one server. It has to resolve identity first and then call the host the DID document names. The reproduce section below shows a case where that matters: the shared entryway host answers `resolveHandle` but does not answer repo reads for this client, while the account's own PDS does.

## Mechanism

The library implements the protocol pieces in OCaml and gives each one a typed interface.

- Identity: `Identity.resolve_handle` asks the entryway for a DID. `Did_plc.resolve` reads the DID document from the PLC directory. `Identity.resolve` returns the DID, the handle, and the PDS.
- Repositories: `Repo.describe_repo_parsed`, `Repo.list_records_parsed`, and `Repo.get_record_parsed` read a public repo without a session and return records, not raw JSON.
- Protocol data: `Cid`, `Car`, `Mst`, and `Dag_cbor` decode and check repository blocks. `Lexicon` parses lexicon JSON and can generate OCaml.
- Auth and hosted services: `Oauth` covers PKCE and DPoP. Other modules wrap AppView, Ozone, chat, video, and Jetstream.

The package does not host a PDS, chat service, or video transcoder. See the scope table in the [README](../README.md#client-only).

## Measured results

All runs used the OCaml 5.3.0 `ocaml/opam` Docker image (Debian 12, arm64) on a laptop on a home network, on 2026-12-03.

| Measurement | Result |
| --- | --- |
| Source size | 67 `.ml` files under `src/`, 31044 lines |
| Offline test suite, `dune runtest -p atproto` | 68 test executables report `Ran:` lines, which sum to 745 test cases, exit 0 |
| `examples/quickstart.exe`, 10 runs, whole process wall time | min 1593 ms, median 2018.5 ms, max 2693 ms |
| `examples/did_document.exe`, 10 runs | min 1787 ms, median 2424 ms, max 2965 ms |
| `examples/public_repo.exe`, 10 runs | min 1283 ms, median 1635.5 ms, max 2922 ms |

The timings include process start and several network round trips each, so they measure the examples end to end, not the library alone. A first batch of the same loop gave medians of 1704 ms for `did_document` and 2303.5 ms for `public_repo`, so treat the figures as seconds, not as a benchmark.

### A finding from the public-network runs

For `jay.bsky.team` on 2026-12-03, calling `describeRepo` on `bsky.social` with this client returned `MethodNotImplemented`, and `listRecords` returned no records. The same calls against the account's PDS (`morel.us-east.host.bsky.network`) worked. A plain `curl` of the `bsky.social` URL returned 200, so the difference is in how the client sends the request (the library puts the query pairs in a GET body). That is a client behavior to fix in `src/`, which this documentation change does not touch. `examples/public_repo.ml` avoids it by resolving the PDS first, which is also the portable approach.

On the same day an unauthenticated `Feed.search_posts` call to `public.api.bsky.app` returned HTTP 403, so the quick start no longer uses it.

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

Show the entryway difference with `curl`, then with the PDS host from the `did_document` output:

```shell
curl -s -o /dev/null -w "%{http_code}\n" "https://bsky.social/xrpc/com.atproto.repo.describeRepo?repo=jay.bsky.team"
curl -s "https://morel.us-east.host.bsky.network/xrpc/com.atproto.repo.describeRepo?repo=jay.bsky.team" | head -c 120
```

The account and its PDS can change over time, so re-run `examples/did_document.exe` to find the current host.
