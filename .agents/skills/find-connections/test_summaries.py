"""Run with python3 .agents/skills/find-connections/test_summaries.py."""

import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path


class SummaryIndexTest(unittest.TestCase):
    keywords = ["cache locality", "PGO", "C++", "frequency", "inlining"]
    principles = ["Make common cases cheaper.", "Measure the cost of rare cases."]

    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name)
        shutil.copy(Path(__file__).with_name("summaries.py"), self.root)
        for folder in ("blog/_posts", "books/_posts"):
            (self.root / folder).mkdir(parents=True)
        self.post = Path("blog/_posts/2026-01-01-a-post.md")
        self.book = Path("books/_posts/2026-01-01-a-book.md")
        (self.root / self.post).write_bytes(b'---\ntitle: "Post"\n---\nBody.\n')
        (self.root / self.book).write_bytes(b'---\ntitle: "Book"\nauthor: "A"\n---\nReview.\n')

    def git(self, *args):
        return subprocess.check_output(["git", *args], cwd=self.root, text=True).strip()

    def blob(self, path):
        return self.git("hash-object", "--", path)

    def command(self, *args, prose="", status=0, keywords=None, principles=None, env=None):
        if args[0] == "write":
            keywords = self.keywords if keywords is None else keywords
            principles = self.principles if principles is None else principles
            args = (*args, "--keywords", *keywords, "--principles", *principles)
        result = subprocess.run(
            [sys.executable, "summaries.py", *args], cwd=self.root,
            input=prose, text=True, capture_output=True, env=env,
        )
        self.assertEqual(result.returncode, status, result.stderr)
        return result

    def test_refresh_only_changed_posts(self):
        self.git("init", "-q")
        self.git("add", self.post, self.book)
        rows = self.command("check", status=1).stdout.splitlines()
        self.assertEqual(len(rows), 2)
        for row in rows:
            state, path, digest = row.split("\t")
            self.assertEqual(state, "missing")
            self.assertEqual(digest, self.git("rev-parse", f":{path}"))
            self.command("write", path, digest, prose="A summary.")
        trace = self.root / "trace"
        self.assertEqual(self.command("check", env={**os.environ, "GIT_TRACE": str(trace)}).stdout, "")
        self.assertNotIn("hash-object", trace.read_text())
        self.assertIn("Book by A\tA summary.", self.command("scan").stdout)

        source = self.root / self.post
        old_hash = self.blob(self.post)
        source.write_bytes(source.read_bytes() + b"More.\n")
        digest = self.blob(self.post)
        self.assertEqual(self.command("check", status=1).stdout, f"stale\t{self.post}\t{digest}\n")
        self.assertNotIn(str(self.post), self.command("scan", status=1).stdout)
        self.command("write", self.post, old_hash, prose="Obsolete.", status=1)
        self.command("write", self.post, digest, prose="  ", status=1)
        self.git("add", self.post)
        self.assertEqual(self.command("check", status=1).stdout, f"stale\t{self.post}\t{digest}\n")
        self.command("write", self.post, digest, prose="Updated.")
        self.assertIn("Post\tUpdated.", self.command("scan").stdout)

    def test_untracked_and_partially_staged(self):
        self.git("init", "-q")
        self.git("add", self.book)
        self.command("write", self.book, self.blob(self.book), prose="Review.")
        path = self.post.with_name("2026-01-01-reader's notes.md")
        (self.root / self.post).rename(self.root / path)
        first = self.blob(path)
        self.assertEqual(self.command("check", status=1).stdout, f"missing\t{path}\t{first}\n")
        self.command("write", path, first, prose="Draft.")
        self.git("add", path)
        (self.root / path).write_text("Another change.\n")
        second = self.blob(path)
        self.assertNotEqual(first, second)
        self.assertEqual(self.command("check", status=1).stdout, f"stale\t{path}\t{second}\n")
        self.assertEqual(self.git("rev-parse", f":{path}"), first)

    def test_git_normalization(self):
        self.git("init", "-q")
        (self.root / ".gitattributes").write_text("*.md text eol=lf\n")
        source = self.root / self.post
        blob_id = self.blob(self.post)
        source.write_bytes(source.read_bytes().replace(b"\n", b"\r\n"))
        self.assertEqual(self.blob(self.post), blob_id)
        self.command("write", self.post, blob_id, prose="Text.")
        self.assertNotIn(str(self.post), self.command("check", status=1).stdout)

    def test_metadata_validation_and_scan(self):
        digest = self.blob(self.post)
        args = ("write", self.post, digest)
        self.command(*args, prose="Text.", keywords=self.keywords[:4], status=1)
        self.command(*args, prose="Text.", keywords=self.keywords + ["pgo"], status=1)
        self.command(*args, prose="Text.", principles=[" "], status=1)
        self.command(*args, prose="Text.", principles=self.principles * 2, status=1)
        self.command(*args, prose="Text.")
        # The book is still missing, so scan includes the post but exits nonzero.
        full = self.command("scan", status=1).stdout.strip().split("\t")
        self.assertEqual(full, [str(self.post), "Post", "Text.", ", ".join(self.keywords),
                                " ".join(self.principles)])
        short = self.command("scan", "--principles-only", status=1).stdout.strip().split("\t")
        self.assertEqual(short, [str(self.post), "Post", " ".join(self.principles)])

        target = self.root / "summaries" / "posts" / self.post.name
        original = target.read_text()
        for line in ("keywords: ", "principles: "):
            target.write_text(original.replace(line, line + "invalid"))
            self.assertIn(f"stale\t{self.post}", self.command("check", status=1).stdout)
            self.assertEqual(self.command("scan", status=1).stdout, "")
        target.write_text("\n".join(s for s in original.splitlines()
                                     if not s.startswith(("keywords:", "principles:"))))
        self.assertIn(f"stale\t{self.post}", self.command("check", status=1).stdout)

    def test_rename(self):
        digest = self.blob(self.post)
        self.command("write", self.post, digest, prose="Old entry.")
        (self.root / self.post).rename(self.root / self.post.with_name("new.md"))
        result = self.command("scan", status=1)
        self.assertIn(f"orphan\tposts/{self.post.name}", result.stderr)
        self.assertIn("missing\tblog/_posts/new.md", result.stderr)
        self.assertNotIn("Old entry.", result.stdout)

    def test_rich_ideas_are_searchable_and_versioned(self):
        digest = self.blob(self.post)
        args = ("write", self.post, digest)
        ideas = self.principles + ["An observation.", "Another observation."]
        details = {
            "mechanisms": "Interest spreads through imitation.",
            "methodology": "Compare plots across novels.",
            "analogies": "A character mirrors a rival.",
            "trade_offs": "Compression can hide examples.",
            "themes": "Rivalry",
            "personal_reflections": "The reviewer reread the story.",
            "related_works": 'A title with "quotes": Part 2',
        }
        flags = [arg for key, value in details.items()
                 for arg in ("--" + key.replace("_", "-"), value)]
        self.command(*args, *flags, principles=ideas, prose="Review.")
        target = self.root / "summaries" / "posts" / self.post.name
        original = target.read_text()
        self.assertIn("schema_version: 2\n", original)
        scan = self.command("scan", status=1).stdout
        self.assertEqual(len(scan.splitlines()), 1)
        for key, value in details.items():
            self.assertIn(f"{key}={value}", scan)
        short = self.command("scan", "--principles-only", status=1).stdout
        self.assertIn(" ".join(ideas), short)
        self.assertNotIn(details["methodology"], short)

        version = "schema_version: 2\n"
        method = 'methodology: ["Compare plots across novels."]\n'
        for line, invalid in ((version, "schema_version: 1\n"), (method, "methodology: null\n")):
            for replacement in ("", line * 2, invalid):
                target.write_text(original.replace(line, replacement))
                self.assertIn(f"stale\t{self.post}", self.command("check", status=1).stdout)
                self.assertEqual(self.command("scan", status=1).stdout, "")
        for bad in ([""], ["Novel", " novel "], ["a\tb"]):
            self.command(*args, "--themes", *bad, prose="Review.", status=1)
            target.write_text(original.replace('themes: ["Rivalry"]', 'themes: ' + json.dumps(bad)))
            self.assertIn(f"stale\t{self.post}", self.command("check", status=1).stdout)

    def test_refresh_clears_obsolete_ideas_and_repairs_corrupt_cache(self):
        args = ("write", self.book, self.blob(self.book))
        self.command(*args, "--themes", "Old idea", prose="Review.")
        self.command(*args, prose="Revised.")
        target = self.root / "summaries" / "books" / self.book.name
        expected = target.read_bytes()
        self.assertIn(b"themes: []", expected)
        self.assertNotIn(b"Old idea", expected)
        target.write_bytes(b"\xff")
        self.assertIn(f"stale\t{self.book}", self.command("check", status=1).stdout)
        self.command(*args, prose="Revised.")
        self.assertEqual(target.read_bytes(), expected)

    def test_same_filename_in_both_collections(self):
        book = self.book.with_name(self.post.name)
        (self.root / self.book).rename(self.root / book)
        for source, folder in ((self.post, "posts"), (book, "books")):
            digest = self.blob(source)
            self.command("write", source, digest, prose=f"Summary for {folder}.")
            target = self.root / "summaries" / folder / source.name
            self.assertIn(f"source: {source}", target.read_text())
        result = self.command("scan")
        self.assertEqual(result.stderr, "")
        self.assertIn(f"{self.post}\tPost\tSummary for posts.", result.stdout)
        self.assertIn(f"{book}\tBook by A\tSummary for books.", result.stdout)


if __name__ == "__main__":
    unittest.main()
