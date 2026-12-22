(lang dune 3.11)
(name atproto)
(version 2.1.0)
(generate_opam_files true)

(license MIT)
(authors "david-engelmann <david.engelmann44@gmail.com>")
(maintainers "david-engelmann <david.engelmann44@gmail.com>")
(source
 (github david-engelmann/atproto))
(documentation "https://david-engelmann.github.io/atproto/")

(package
 (name atproto)
 (synopsis "Typed OCaml toolkit for the AT Protocol")
 (description
  "Typed OCaml toolkit for the AT Protocol. Resolve identities, read and write repositories, follow the firehose, and call AppView, Ozone, and hosted Bluesky products (chat, video, Jetstream) from one library. Protocol pieces — XRPC, CID/CAR/MST, lexicons, OAuth/DPoP — are implemented here, not left as raw HTTP.\n\nThis package is a client. It does not host a PDS, chat service, video transcoder, Tap, SMS gateway, or push backend. An HTTP/2 TLS client is included for XRPC calls that need status and response headers.\n\nPublic modules include Auth, Session, Actor, Feed, Graph, Bookmark, Video, Unspecced, Labeler, Chat, Ozone, Admin, Repo, Repo_sync, Server, Identity, Did_plc, Did_web, Did_key, Sync, Cid, Car, Dag_cbor, Mst, Tid, At_uri, Lexicon, Temp, Firehose, Websocket, Jetstream, Oauth, Oauth_scope, Label, Xrpc, Error, Syntax, Embed, Facet, Records, Notification, Draft, Contact, Ageassurance, Moderation, Site, Germnetwork, Http_client, Request, Response, Star (DASL STAR archives), Structured_field (RFC 9651), and experimental Space_xrpc / Space_credential / Space_mac / Space_sync / Space_commit / Lt_hash / At_uri.Space / Oauth_scope.Space (permissioned data as merged in bluesky-social/atproto#6031: com.atproto.space.* client, space credentials, MAC-verified reads, STAR repo sync, space: OAuth scopes; no space host). Password chat clients send atproto-proxy (default did:web:api.bsky.chat#bsky_chat, the session DID-document #bsky_chat service, or ATP_CHAT_DID). OAuth DPoP cannot be proxied; list_convos_service / get_messages_service / send_message_service call api.bsky.chat with a getServiceAuth JWT.\n\nVideo support is a client for the hosted video service (byte upload + job-status poll). This package does not host an OAuth client-metadata document or browser login.\n\nInstall with `opam install atproto` (run `opam update` if the mirror lags). Requires OCaml >= 4.14.1 and < 5.4 (CI: 4.14.1 and 5.3.0). Jane Street core / async / ppx_jane are pinned to >= v0.16.0 and < v0.18~ (v0.16 on OCaml 4.14, v0.17 on OCaml 5.1-5.3). System libzstd is required. CI builds and tests on Linux and macOS.")
 (tags
  (atproto bluesky xrpc lexicon))
 (depends
  (ocaml
   (and (>= 4.14.1) (< 5.4)))
  (core
   (and
    (>= v0.16.0)
    (< v0.18~)))
  (async
   (and
    (>= v0.16.0)
    (< v0.18~)))
  (uri
   (>= 4.2.0))
  yojson
  ptime
  ; 5.10.2, 5.10.3, 6.1.3 and 6.1.4 crash on macOS and musl: ocsigen/lwt#1172.
  (lwt
   (and
    (>= 5.6.1)
    (<> 5.10.2)
    (<> 5.10.3)
    (<> 6.1.3)
    (<> 6.1.4)))
  (h2
   (>= 0.10.0))
  (h2-lwt-unix
   (>= 0.10.0))
  (httpaf
   (>= 0.7.1))
  httpaf-lwt-unix
  (cohttp
   (>= 5.1.0))
  cohttp-lwt-unix
  cohttp-async
  ssl
  lwt_ssl
  jose
  (digestif
   (>= 1.1.2))
  (mirage-crypto-ec
   (>= 1.2.0))
  (mirage-crypto-rng
   (>= 1.2.0))
  zarith
  (zstd
   (>= 0.4))
  (ppx_jane
   (and
    (>= v0.16.0)
    (< v0.18~)))
  (ounit2 :with-test)))
