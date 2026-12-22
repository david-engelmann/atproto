---
name: Install
about: opam, pin, or dune build problems
title: ""
labels: ""
---

**What failed**
`opam install atproto`, `opam pin`, `opam install . --deps-only`, or `dune build -p atproto`.

**Environment**
- OCaml version (must be `>= 4.14.1`; CI is 4.14.1, 5.3.0 and 5.5.2):
- opam version / switch:
- OS:
- System libzstd (opam `zstd` / Jetstream dict-zstd; Ubuntu/Debian `libzstd-dev`, macOS Homebrew `zstd`):

**Command and output**
Paste the command and the error.

**2.2.0** is the current release (macOS and OCaml 5.4 or later need it). Install with:

```shell
opam update
opam install atproto
```

For an unreleased tip or local clone, pin this repository:

```shell
opam pin add atproto git+https://github.com/david-engelmann/atproto.git
# or: opam pin add atproto .
```

Jetstream dict-zstd needs opam `zstd` / system libzstd (Ubuntu/Debian `libzstd-dev`, macOS Homebrew `zstd`) before `opam install` / `opam pin`.
