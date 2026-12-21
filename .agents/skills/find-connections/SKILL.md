---
name: find-connections
description: >-
  Find related posts, book summaries and cheat sheets for a file under
  blog/_posts/ or books/_posts/. Use for cross-link suggestions, including
  connections across fields where the same idea has different names.
---

# Find Connections

Use the working files in this repository. Blog posts live in `blog/_posts/`,
book summaries in `books/_posts/`, and cheat sheets in `_docs/`. Both kinds of
posts use `YYYY-MM-DD-<slug>.md`. Use local `rg` or `grep` from the repo root.

## 1. Read the input in full

Record the title, tags or category, date, vanity if present, and existing
links. Look at the examples and conclusion as well as the main topic.

Describe the central ideas in two ways before looking for matches.

- **In the author's vocabulary**, collect named concepts, tools, algorithms,
  people, books and aliases. Check references too.
- **In everyday language**, describe what happens and why, leaving out the
  field's vocabulary. What information or constraint changes a decision?
  What does that choice buy, and at what cost? For an optimization, ask
  which cases get cheaper and how they're chosen. For an essay or story,
  look for a tension, response and consequence.

Keep the relationship specific enough to distinguish it from nearby ideas.
For example, “save space” fits many techniques. “Store only changes between
successive versions, so recovering a version requires replaying changes”
suggests looking at backups, video frames and version control.

## 2. Refresh the summary index

For a corpus search, scan the working files, including untracked drafts, from
the repository root. The helper uses Git and Python 3.9+ with the standard
library. Save the output once so reading each batch doesn't repeat the scan.

```sh
index=.agents/skills/find-connections/summaries.py
scan_file=$(mktemp)
python3 "$index" scan > "$scan_file"
```

The helper keeps the original filename and separates the two collections
under this skill's directory.

| Source | Cached summary |
| --- | --- |
| `blog/_posts/<filename>.md` | `summaries/posts/<filename>.md` |
| `books/_posts/<filename>.md` | `summaries/books/<filename>.md` |

Each entry records the source path, Git blob ID (`git_blob`), keywords and
principles. The ID covers the file including front matter, with Git's normal
content filters. The helper reuses IDs from the Git index for matching
working files and hashes edits and new drafts locally. It reads the title
from the cached entry during a scan. You write the summary and both lists.

- For each `missing` or `stale` row, read the source in full and write a short
  standalone paragraph, usually 30–60 words. Keep distinctive terms and
  examples. Explain the mechanism, choice or tension in ordinary language,
  including what changes as a result. For instance, Huffman coding uses
  observed frequencies to give common symbols shorter codes at the expense of
  rare ones. Include secondary ideas a title would miss. For a brief review,
  stick to what the reviewer actually discusses.
- Choose **5–10 distinct keywords**. Include specific terms, alternate names,
  people, tools and secondary topics from the body or references. Prefer
  details the title and paragraph would miss. For example, the review of
  *Range* discusses spaced repetition and interleaved testing.
- Write **1–3 distinct principles** as short, self-contained sentences.
  Explain the relationship in terms a reader in another field could recognize.
  Preserve the conditions and tradeoffs. For fiction or personal writing,
  describe a tension or consequence. Keep each idea grounded in the source.
- Save only that entry with the path and blob ID from the row. Quote each
  keyword or principle as one argument, as in this *Huffman Coding* example.

  ```sh
  python3 "$index" write "$source" "$blob_id" \
    --keywords "Huffman coding" "prefix-free codes" "entropy" "greedy algorithms" \
      "variable-length encoding" "symbol frequencies" "priority queues" "Claude Shannon" \
    --principles "Use observed frequencies to make common cases cheaper, accepting higher costs for rare cases to reduce the average." \
      "When no complete code begins another, the decoder can recognize boundaries without separators." <<'SUMMARY'
  Huffman coding assigns shorter bit strings to common symbols. Repeatedly merging the least frequent symbols builds a prefix-free tree. The post compares its average code length with the entropy of the source.
  SUMMARY
  ```

- `scan` reports pending rows on stderr and exits nonzero if any remain.
  For a freshness check alone, use `python3 "$index" check`. If a source
  changed before saving, check again and reread it. Never refresh a blob ID
  without reviewing the changes. A missing or invalid list also marks an
  entry stale. Preserve accurate prose when repairing metadata. Leave current
  entries untouched. After refreshing, rerun `python3 "$index" scan > "$scan_file"`.
  Orphan reports indicate a removed or renamed source. Scans ignore these
  files. If the index is unavailable, compare the original posts directly.

## 3. Find candidates in two independent ways

Run both passes even if one already produces plenty of matches.

### Shared ideas across fields

For each relationship, think of other places it might occur. Consider every
post and book summary against it, including those with no shared keywords or
tags. Scan the complete index in batches. Each line contains the source path,
title (including book author when present), summary, keywords and principles
separated by tabs. Use the principles to find shared mechanisms and the
keywords and prose to catch secondary ideas. For a separate pass focused on
analogies, `scan --principles-only` shows just the path, title and principles.

```sh
wc -l < "$scan_file"
sed -n '1,40p' "$scan_file"
```

Continue with `41,80p`, `81,120p` and so on through the line count. Reuse
the same temporary path across commands and remove it when done.
For ambiguous summaries, read the introduction, examples or conclusion. Ask what
plays the same role in each piece. Follow leads using the *other* field's
terms, even when those terms never appear in the input. Keep these candidates
separate until you've checked them against the text.

### Direct references and topic overlap

Use the index keywords to suggest alternate names and related terms. Search
**full bodies** in both directories for the input's concepts, aliases and
proper names even when the index has no match. Group variants in searches such as
`rg -il 'map-?reduce|map reduce' blog/_posts books/_posts`. Check shared tags
as a secondary signal.

Concrete names often reveal an idea hidden in an unrelated post. For example,
posts about learning from AI and textbooks may mention only `ChatGPT` or
`Ahlfors`. Search relevant product names, author surnames, library names and
functions. The post *On Lifetime* discusses triangulation and convex hulls
despite its `opinion` tag.

## 4. Verify and rank

- Exclude the input and destinations already linked anywhere in it, including
  book reviews. Check inline, reference-style and HTML links. Normalize site
  and localhost URLs, Liquid variables (`{{blog}}`, `{{books}}`, `{{site.url}}`),
  relative paths, queries and fragments. Match by destination. An unlinked
  mention is eligible.
- Read the relevant passages in both pieces. For an analogy, identify the
  concrete counterparts and explain how the same relationship works in both.
  Drop matches that amount to “both use data” or “both improve efficiency.”
  A shared word, tag or person alone is also insufficient.
- Rank a well-supported shared principle alongside a direct connection.
  Before trimming, keep the strongest cross-field example if one holds up,
  especially when several direct matches make the same point. Never force one.
- Prefer earlier posts and label relevant later ones. Include books of any
  date unless the user narrows the scope.

## 5. Check cheat sheets

Search titles and section headings with `rg '^(title:|#{2,3} )' _docs`.
For each input concept, check the relevant sections in the files. Flag
each actual overlap with the file and specific heading. Avoid inferring
coverage from a broad topic alone.

## 6. Report

Use the sections below for a full search. Respect a request for a narrower
comparison. Give a one-line reason and a ready-to-paste link for each
recommendation. For cross-field matches, name both concrete examples in
that line so the author can see the connection.

- **Related posts** — `[Title]({{blog}}/YYYY/MM/DD/<slug>.html)`
- **Related book summaries** — `[Title]({{books}}/YYYY/MM/DD/<slug>.html)`
- **Cheat-sheet concepts to flag** — concept, `_docs/<topic>/<name>.md` and
  section heading. Verify the URL against the site configuration or an
  existing link if linking.

Build dated URLs from filenames. Verify each suggestion exists. Lead with
the strongest connections, typically up to ten per list. Say when a section
has no matches and omit already-linked items entirely.
