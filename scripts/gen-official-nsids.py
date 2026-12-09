#!/usr/bin/env python3
"""Generate lexicons/official-nsids.json from the official lexicon repos.

Since late 2026 the canonical lexicons live in two repositories:
bluesky-social/atproto `lexicons/` holds `com.atproto.*` and `tools.ozone.*`,
and bluesky-social/bsky `lexicons/` holds `app.bsky.*`, `chat.bsky.*`, and
`network.bsky.*`. This writes one compact NSID + main-def-type snapshot over
both, pinned at one SHA per repository, not the lexicon JSON bodies.

Usage:
  scripts/gen-official-nsids.py
  scripts/gen-official-nsids.py ATPROTO_SHA BSKY_SHA
  scripts/gen-official-nsids.py ATPROTO_SHA BSKY_SHA /path/atproto/lexicons /path/bsky/lexicons
"""

from __future__ import annotations

import json
import sys
import tarfile
import tempfile
import urllib.request
from pathlib import Path

DEFAULT_ATPROTO_SHA = "ba4721bc410c3c3c9aba906497a3b24ba4f135d6"
DEFAULT_BSKY_SHA = "cfaf2d9b0efd573fa142e42bb7c05dc9af55be8a"
MAIN_TYPES = ("query", "procedure", "subscription", "record", "permission-set")
TARBALL_URL = "https://codeload.github.com/bluesky-social/{repo}/tar.gz/{sha}"


def repo_root() -> Path:
    return Path(__file__).resolve().parent.parent


def load_lexicon_dir(lexicon_dir: Path) -> tuple[list[dict], int]:
    files = sorted(lexicon_dir.rglob("*.json"))
    entries: list[dict] = []
    for path in files:
        data = json.loads(path.read_text(encoding="utf-8"))
        nsid = data.get("id")
        main = (data.get("defs") or {}).get("main")
        if not isinstance(nsid, str) or not isinstance(main, dict):
            continue
        kind = main.get("type")
        if kind in MAIN_TYPES:
            entries.append({"id": nsid, "type": kind})
    entries.sort(key=lambda e: (e["id"], e["type"]))
    return entries, len(files)


def fetch_lexicon_dir(repo: str, sha: str, dest: Path) -> Path:
    url = TARBALL_URL.format(repo=repo, sha=sha)
    tarball = dest / f"{repo}.tar.gz"
    with urllib.request.urlopen(url) as resp, tarball.open("wb") as out:
        out.write(resp.read())
    target = dest / repo
    target.mkdir()
    with tarfile.open(tarball, "r:gz") as tar:
        members = [m for m in tar.getmembers() if "/lexicons/" in m.name]
        if hasattr(tarfile, "data_filter"):
            tar.extractall(target, members=members, filter="data")
        else:
            tar.extractall(target, members=members)
    matches = list(target.glob("*/lexicons"))
    if not matches:
        raise SystemExit(f"no lexicons/ directory in {repo} tarball for {sha}")
    return matches[0]


def resolve_lexicon_dir(arg: str) -> Path:
    lexicon_dir = Path(arg).resolve()
    if lexicon_dir.name != "lexicons" and (lexicon_dir / "lexicons").is_dir():
        lexicon_dir = lexicon_dir / "lexicons"
    if not lexicon_dir.is_dir():
        raise SystemExit(f"lexicon tree not found: {arg}")
    return lexicon_dir


def write_manifest(
    atproto_sha: str, atproto_dir: Path, bsky_sha: str, bsky_dir: Path, out: Path
) -> None:
    atproto_entries, atproto_files = load_lexicon_dir(atproto_dir)
    bsky_entries, bsky_files = load_lexicon_dir(bsky_dir)
    seen: dict[str, str] = {}
    entries: list[dict] = []
    for repo, repo_entries in (("atproto", atproto_entries), ("bsky", bsky_entries)):
        for e in repo_entries:
            if e["id"] in seen:
                raise SystemExit(
                    f"{e['id']} is defined in both {seen[e['id']]} and {repo}"
                )
            seen[e["id"]] = repo
            entries.append({**e, "repo": repo})
    entries.sort(key=lambda e: (e["id"], e["type"]))
    counts: dict[str, int] = {t: 0 for t in MAIN_TYPES}
    for e in entries:
        counts[e["type"]] += 1
    manifest = {
        "source": "https://github.com/bluesky-social/atproto",
        "sha": atproto_sha,
        "bsky_source": "https://github.com/bluesky-social/bsky",
        "bsky_sha": bsky_sha,
        "main_types": list(MAIN_TYPES),
        "lexicon_json_count": atproto_files + bsky_files,
        "nsid_count": len(entries),
        "counts": counts,
        "nsids": entries,
    }
    out.parent.mkdir(parents=True, exist_ok=True)
    out.write_text(json.dumps(manifest, indent=2) + "\n", encoding="utf-8")
    print(
        f"wrote {out} ({len(entries)} NSIDs from {atproto_files + bsky_files} "
        f"lexicon JSON files at atproto {atproto_sha} and bsky {bsky_sha})"
    )


def main(argv: list[str]) -> int:
    if len(argv) not in (1, 3, 5):
        raise SystemExit(__doc__)
    atproto_sha = argv[1] if len(argv) > 1 else DEFAULT_ATPROTO_SHA
    bsky_sha = argv[2] if len(argv) > 2 else DEFAULT_BSKY_SHA
    out = repo_root() / "lexicons" / "official-nsids.json"
    if len(argv) == 5:
        write_manifest(
            atproto_sha,
            resolve_lexicon_dir(argv[3]),
            bsky_sha,
            resolve_lexicon_dir(argv[4]),
            out,
        )
        return 0
    with tempfile.TemporaryDirectory(prefix="atproto-lexicons-") as tmp:
        atproto_dir = fetch_lexicon_dir("atproto", atproto_sha, Path(tmp))
        bsky_dir = fetch_lexicon_dir("bsky", bsky_sha, Path(tmp))
        write_manifest(atproto_sha, atproto_dir, bsky_sha, bsky_dir, out)
    return 0


if __name__ == "__main__":
    raise SystemExit(main(sys.argv))
