---
name: find-connections
description: >-
  Find related posts, book summaries and cheat sheets for a file under
  blog/_posts/ or books/_posts/. Use for cross-link suggestions, including
  connections across fields where the same idea has different names.
  Also use to refresh or rebuild the connection index for these collections.
---

# Find Connections

Use the working files in this repository. Blog posts live in `blog/_posts/`,
book summaries in `books/_posts/`, and cheat sheets in `_docs/`. Both kinds of
posts use `YYYY-MM-DD-<slug>.md`. Use local `rg` or `grep` from the repo root.
For index maintenance without a target post, go directly to step 2.

## 1. Read the input in full

Record the title, tags or category, date, vanity if present, and existing
links. Look at the examples and conclusion as well as the main topic.

Describe the central and secondary ideas in two ways before looking for matches.
Include how the author investigated the subject and what the blogger took away
from the experience, even if neither appears in the title.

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

The helper records the source path, Git blob ID (`git_blob`) and
`schema_version`. Git's normal content filters apply to the entire source
including front matter. Reuse Git's indexed IDs for matching working files
and hash edited and new drafts locally. Changing the extraction rules in a way
that requires revisiting older entries calls for a bump to `SCHEMA_VERSION`
in `summaries.py`. A version mismatch makes the entry stale even for unchanged
source text. The helper validates the format. You supply the analysis.

### Extract ideas by section

For every missing or stale entry read the source in full. For large rebuilds,
work in batches and collect evidence by section before consolidating each piece.
Read introductions, asides, examples, conclusions and related links too. For
books, index what the blogger wrote about the work. Keep a character's views,
the book author's claims and the reviewer's reactions distinct.

Consider each question independently. A topic can match another piece's
method, example or personal experience even if their conclusions differ.

| Field | What to look for |
| --- | --- |
| Summary and `keywords` | What is the subject? Which examples, people, tools, names and aliases help find it? |
| `principles` | Which relationships transfer to other fields? What conditions make them hold? |
| `mechanisms` | Which concrete steps or causes produce the result? |
| `methodology` | How did someone discover, explain or test it? Which observations did they compare? |
| `analogies` | What plays the same role in another setting? Where does the comparison break down? |
| `trade_offs` | What improves, at what cost, and for whom? |
| `themes` | Which broader questions or tensions recur, especially in fiction? |
| `personal_reflections` | What surprised the blogger, changed their mind or prompted another project? |
| `related_works` | Which specific works does the text connect or compare, even without a hyperlink? |

### Consolidate and check

- Group repeated ideas and keep distinct secondary observations. Write a standalone
  paragraph (usually 30–60 words), 5–10 distinct keywords, and one or more
  self-contained principles in everyday language. Scale coverage to the number
  of ideas in the source. There is no upper bound on principles.
- Write short entries for the other fields where supported. Leave inapplicable
  lists empty. Keep concrete counterparts for analogies and preserve uncertainty.
  Check the passage around each reference. Skip automatic “Mentioned by”
  backlinks and lists of everything published that year. Older URLs can point
  to the wrong post. Check the named work against the surrounding prose.
  Remove duplication across fields.
- Recheck comparisons and first-person remarks in the conclusion. A technical
  post can explain how the author learns as well as how a library works.
- Before saving, consider what someone researching the method or the author's
  experience would miss if they only saw the subject. For example, a comparison
  of novels might illustrate how to find a shared pattern across very different
  plots as well as describing a theory of desire.
- Save with the source path and blob ID from the row. Quote each list item as
  one argument. Replace underscores with hyphens in flags such as
  `--trade-offs` and `--personal-reflections`. Omitted optional flags store
  empty lists. This example uses *Deceit, Desire and the Novel*.

  ```sh
  python3 "$index" write "$source" "$blob_id" \
    --keywords "mimetic desire" "triangular desire" "comparative literature" "René Girard" "Cervantes" \
    --principles "Someone else's interest can make an object desirable." "Rivalry can intensify when people see each other as peers." \
    --methodology "Compare relationships across novels to find the same triangular pattern beneath different plots." \
    --themes "Imitation and rivalry" \
    --personal-reflections "The reviewer's interest in the novels grew despite finding the criticism repetitive." \
    --related-works "Don Quixote" "The Red and the Black" "Remembrance of Things Past" <<'SUMMARY'
  René Girard studies how a third person shapes what a character wants. Across novels by Cervantes, Stendhal, Proust and Dostoevsky, a model for what to desire can also become a rival.
  SUMMARY
  ```

- `scan` reports pending rows on stderr and exits nonzero if any remain. For
  a freshness check alone, use `python3 "$index" check`. If a source changed
  before saving, check again and reread it. Never update just a version or
  hash. Preserve accurate prose when repairing metadata. After refreshing,
  rerun `python3 "$index" scan > "$scan_file"`. Orphans indicate removed or
  renamed sources. Scans ignore them. If the index is unavailable, compare
  original posts directly. For index maintenance alone, stop after validation.

## 3. Find candidates in two independent ways

Run both passes even if one already produces plenty of matches.

### Shared ideas across fields

For each relationship, think of other places it might occur. Consider every
post and book summary against it, including those with no shared keywords or
tags. Scan the complete index in batches. Each line contains the source path,
title (including book author when present), summary, keywords and principles,
then populated fields labeled `key=value`, separated by tabs. Compare across
fields. A search about extracting themes should also consider how a reviewer
compared books or why a reader reread a novel. Scan the full rows even if an
optional `scan --principles-only` pass finds matches. That shorter view omits
methods, analogies and reflections.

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

Use keywords, related works and examples from the input to suggest alternate
names and related terms. Search **full bodies** in both directories for
the input's concepts, aliases and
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

Search titles and section headings with `rg '^(title:|#{1,6} )' _docs`.
Also search the text of likely files for each concept and its aliases. Flag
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

Build dated URLs from filenames. Verify each suggestion exists. Check the
rendered path or an existing link for slugs with punctuation or repeated
hyphens, which Jekyll may normalize. Lead with
the strongest connections, typically up to ten per list. Say when a section
has no matches and omit already-linked items entirely.
