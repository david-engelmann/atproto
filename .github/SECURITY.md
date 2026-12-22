# Security Policy

## Supported Versions

**2.2.0** is the current release (OCaml **>= 4.14.1** and **< 5.4**;
CI tests **4.14.1** and **5.3.0**). Jane Street packages resolve to
v0.16 on 4.14 and v0.17 on 5.1–5.3. Earlier releases (**2.1.0**,
**2.0.0**, **1.0.2**) get no fixes; upgrade to 2.2.0. This library does not host a PDS,
chat service, video transcoder, Tap, SMS gateway, or push backend.

## Fixed in 2.0.0: secp256k1 randomness

In **1.0.2 and earlier**, `K256.sign` drew ECDSA nonces from OCaml's
`Random`, which is not a cryptographic generator, and `K256.generate`
drew private keys from it. Every ES256K signature the library made
(PLC operations, repo commits, labels, service auth) is affected.
`Random` is reseeded from a small system seed and is not designed for
cryptographic use. No practical attack is known, but keys and nonces
drawn from it fall short of what secp256k1 assumes, and an ECDSA nonce
that can be predicted exposes the signing key.

2.0.0 and later sign with deterministic RFC 6979 nonces and generate keys with
`Mirage_crypto_rng`. If you signed with a secp256k1 key in 1.0.2 or
earlier, or generated one with `K256.generate`, rotate it: for a
`did:plc`, add a new rotation or signing key with a PLC operation and
remove the old one. P-256 (`P256`) signing used mirage-crypto-ec
(RFC 6979) and is not affected. OAuth PKCE verifiers, DPoP `jti`s,
CSRF tokens, and `Xrpc.random_jti` also moved to the CSPRNG. The
experimental 1.0.2 `Space_commit.random_ikm`, which drew MAC key
material from `Random`, is gone in 2.0.0.

## Reporting a Vulnerability

Report security issues privately via
[GitHub Security Advisories](https://github.com/david-engelmann/atproto/security/advisories)
on this repository.
