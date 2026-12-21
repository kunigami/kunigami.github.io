"""Check, read and save the find-connections summary index from the repo root."""

import argparse
import json
import os
import subprocess
import sys
from pathlib import Path


CACHE = Path(__file__).resolve().parent / "summaries"
COLLECTIONS = {Path("blog/_posts"): "posts", Path("books/_posts"): "books"}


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
    return f"---\nsource: {source}\ngit_blob: {blob_id}\n"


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


def valid_list(items, minimum, maximum):
    return (
        isinstance(items, list)
        and minimum <= len(items) <= maximum
        and all(isinstance(x, str) and x.strip() and x.isprintable() for x in items)
        and len({x.strip().casefold() for x in items}) == len(items)
    )


def read_entry(target, header):
    if not target.exists():
        return None
    cached = target.read_text(encoding="utf-8")
    if not cached.startswith(header):
        return None
    fields, _, body = cached[len(header):].partition("---\n\n# ")
    title, _, summary = body.partition("\n\n")
    if not title.strip() or "\n" in title or not summary.strip():
        return None
    # JSON arrays are valid YAML flow sequences and need no YAML dependency.
    try:
        keywords, principles = fields.splitlines()
        if not keywords.startswith("keywords: ") or not principles.startswith("principles: "):
            return None
        keywords = json.loads(keywords.removeprefix("keywords: "))
        principles = json.loads(principles.removeprefix("principles: "))
    except ValueError:
        return None
    if valid_list(keywords, 5, 10) and valid_list(principles, 1, 3):
        return title, summary.strip(), keywords, principles
    return None


def save(source, target, expected, summary, keywords, principles):
    summary = summary.strip()
    if not summary:
        sys.exit("Supply a nonempty summary on stdin.")
    if not valid_list(keywords, 5, 10) or not valid_list(principles, 1, 3):
        sys.exit("Supply 5–10 distinct keywords and 1–3 distinct principles as nonempty lines.")
    # Verify the same snapshot we use for the title, even if the index changed.
    data = source.read_bytes()
    blob_id = git("hash-object", f"--path={source}", "--stdin", data=data).decode("ascii").strip()
    if blob_id != expected:
        sys.exit(f"{source} changed. Read it again before saving.")
    title = post_title(source, data)
    target.parent.mkdir(parents=True, exist_ok=True)
    content = (
        entry_header(source, blob_id)
        + f"keywords: {json.dumps(keywords, ensure_ascii=False)}\n"
        + f"principles: {json.dumps(principles, ensure_ascii=False)}\n"
        + f"---\n\n# {title}\n\n{summary}\n"
    )
    if not target.exists() or target.read_text(encoding="utf-8") != content:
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
            title, summary, keywords, principles = entry
            fields = [] if principles_only else [" ".join(summary.split()), ", ".join(keywords)]
            print(source, title, *fields, " ".join(principles), sep="\t")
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
    write.add_argument("--principles", nargs="+", required=True, help="1–3 transferable ideas")
    args = parser.parse_args()
    posts = inventory()
    if args.command == "write":
        if args.source not in posts:
            parser.error("Supply a repository-relative post path from check.")
        save(args.source, posts[args.source], args.blob_id, sys.stdin.read(),
             args.keywords, args.principles)
    else:
        return inspect(posts, args.command == "scan", getattr(args, "principles_only", False))


if __name__ == "__main__":
    sys.exit(main())
