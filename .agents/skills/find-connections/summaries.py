"""Check, read and save the find-connections summary index from the repo root."""

import argparse
import json
import os
import subprocess
import sys
from pathlib import Path


CACHE = Path(__file__).resolve().parent / "summaries"
COLLECTIONS = {Path("blog/_posts"): "posts", Path("books/_posts"): "books"}
SCHEMA_VERSION = 2
# Every field is present on disk. Use [] when a perspective doesn't apply.
FACETS = {
    "mechanisms": "How the process works",
    "methodology": "How the author reached or tested a conclusion",
    "analogies": "Corresponding roles in two different settings",
    "trade_offs": "What a choice buys and what it costs",
    "themes": "Recurring questions or tensions",
    "personal_reflections": "The blogger's own reactions and experiences",
    "related_works": "Specific works the source connects to its ideas",
}
FIELDS = ("keywords", "principles", *FACETS)


def inventory():
    posts = {}
    for directory, subfolder in COLLECTIONS.items():
        if not directory.is_dir():
            sys.exit(f"Missing {directory}. Run from the repository root.")
        for source in sorted(directory.glob("*.md")):
            posts[source] = CACHE / subfolder / source.name
    return posts


def git(*args, data=None):
    try:
        return subprocess.check_output(["git", *args], input=data)
    except FileNotFoundError:
        sys.exit("Git is required to check post blob IDs.")
    except subprocess.CalledProcessError as exc:
        sys.exit(f"git {args[0]} failed with status {exc.returncode}.")


def working_blobs(posts):
    """Reuse stage-zero IDs only where the working file matches the index."""
    blobs = {}
    if Path(".git").exists():
        index = git("ls-files", "--stage", "-v", "-z", "--", *COLLECTIONS)
        for record in index.split(b"\0"):
            if not record:
                continue
            info, path = record.split(b"\t", 1)
            flag, mode, oid, stage = info.split()
            # Skip conflicts, symlinks, skip-worktree and assume-unchanged entries.
            if flag == b"H" and mode.startswith(b"100") and stage == b"0":
                blobs[Path(os.fsdecode(path))] = oid.decode("ascii")
        changed = git("diff-files", "--name-only", "-z", "--", *COLLECTIONS)
        for path in changed.split(b"\0"):
            if path:
                blobs.pop(Path(os.fsdecode(path)), None)

    # One Git call for any edited files, new drafts or files outside a checkout.
    pending = [source for source in posts if source not in blobs]
    if pending:
        ids = git("hash-object", "--", *pending).decode("ascii").splitlines()
        if len(ids) != len(pending):
            sys.exit("Git did not return a blob ID for every requested post.")
        blobs.update(zip(pending, ids))
    return blobs


def entry_header(source, blob_id):
    return f"---\nsource: {source}\ngit_blob: {blob_id}\nschema_version: {SCHEMA_VERSION}\n"


def post_title(source, data):
    # The site's titles and book authors are single-line front matter fields.
    fields = {}
    front_matter = data.partition(b"\n---")[0].decode("utf-8")
    for line in front_matter.splitlines():
        key, _, value = line.partition(":")
        if key in ("title", "author"):
            fields[key] = value.strip().strip('"')
    title = fields.get("title", source.stem)
    if "author" in fields:
        title += " by " + fields["author"]
    return title


def valid_list(items, minimum=0, maximum=None):
    return (
        isinstance(items, list)
        and minimum <= len(items) and (maximum is None or len(items) <= maximum)
        and all(isinstance(x, str) and x.strip() and x.isprintable() for x in items)
        and len({x.strip().casefold() for x in items}) == len(items)
    )


def valid_metadata(metadata):
    return (
        metadata.keys() == set(FIELDS)
        and valid_list(metadata["keywords"], 5, 10)
        and valid_list(metadata["principles"], 1)
        and all(valid_list(metadata[key]) for key in FACETS)
    )


def read_entry(target, header):
    if not target.exists():
        return None
    try:
        cached = target.read_text(encoding="utf-8")
    except UnicodeDecodeError:
        return None
    if not cached.startswith(header):
        return None
    fields, _, body = cached[len(header):].partition("---\n\n# ")
    title, _, summary = body.partition("\n\n")
    if not title.strip() or "\n" in title or not summary.strip():
        return None
    # JSON arrays are valid YAML flow sequences and need no YAML dependency.
    metadata = {}
    try:
        for line in fields.splitlines():
            key, _, raw = line.partition(": ")
            if key in metadata:
                return None
            metadata[key] = json.loads(raw)
    except ValueError:
        return None
    if valid_metadata(metadata):
        return title, summary.strip(), metadata
    return None


def save(source, target, expected, summary, metadata):
    summary = summary.strip()
    if not summary:
        sys.exit("Supply a nonempty summary on stdin.")
    if not valid_metadata(metadata):
        sys.exit("Supply 5–10 keywords and at least one principle. Use distinct, nonempty single-line items in each list.")
    # Verify the same snapshot we use for the title, even if the index changed.
    data = source.read_bytes()
    blob_id = git("hash-object", f"--path={source}", "--stdin", data=data).decode("ascii").strip()
    if blob_id != expected:
        sys.exit(f"{source} changed. Read it again before saving.")
    title = post_title(source, data)
    target.parent.mkdir(parents=True, exist_ok=True)
    fields = "".join(f"{key}: {json.dumps(metadata[key], ensure_ascii=False)}\n" for key in FIELDS)
    content = entry_header(source, blob_id) + fields + f"---\n\n# {title}\n\n{summary}\n"
    if not target.exists() or target.read_bytes() != content.encode("utf-8"):
        target.write_text(content, encoding="utf-8")


def inspect(posts, scan, principles_only=False):
    pending = 0
    blobs = working_blobs(posts)
    for source, target in posts.items():
        blob_id = blobs[source]
        entry = read_entry(target, entry_header(source, blob_id))
        if not entry:
            state = "stale" if target.exists() else "missing"
            print(state, source, blob_id, sep="\t", file=sys.stderr if scan else sys.stdout)
            pending += 1
        elif scan:
            title, summary, metadata = entry
            fields = [" ".join(metadata["principles"])]
            if not principles_only:
                fields = [" ".join(summary.split()), ", ".join(metadata["keywords"]), *fields]
                fields.extend(f"{key}={' | '.join(metadata[key])}" for key in FACETS if metadata[key])
            print(source, title, *fields, sep="\t")
    for target in sorted(set(CACHE.rglob("*.md")) - set(posts.values())):
        print(f"orphan\t{target.relative_to(CACHE)}", file=sys.stderr)
    if not scan:
        print(f"{len(posts) - pending}/{len(posts)} summaries current", file=sys.stderr)
    return int(pending > 0)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    commands = parser.add_subparsers(dest="command", required=True)
    commands.add_parser("check", help="List missing or stale posts and their Git blob IDs")
    scan = commands.add_parser("scan", help="Print current entries, one per line, in source order")
    scan.add_argument("--principles-only", action="store_true", help="Show path, title and principles")
    write = commands.add_parser("write", help="Save a summary from stdin after checking the blob ID")
    write.add_argument("source", type=Path)
    write.add_argument("blob_id")
    write.add_argument("--keywords", nargs="+", required=True, help="5–10 terms or phrases")
    write.add_argument("--principles", nargs="+", required=True, help="One or more transferable ideas")
    for key, help_text in FACETS.items():
        write.add_argument("--" + key.replace("_", "-"), nargs="+", default=[], help=help_text)
    args = parser.parse_args()
    posts = inventory()
    if args.command == "write":
        if args.source not in posts:
            parser.error("Supply a repository-relative post path from check.")
        save(args.source, posts[args.source], args.blob_id, sys.stdin.read(),
             {key: getattr(args, key) for key in FIELDS})
    else:
        return inspect(posts, args.command == "scan", getattr(args, "principles_only", False))


if __name__ == "__main__":
    sys.exit(main())
