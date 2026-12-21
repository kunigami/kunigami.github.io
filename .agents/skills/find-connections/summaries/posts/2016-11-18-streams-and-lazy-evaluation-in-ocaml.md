---
source: blog/_posts/2016-11-18-streams-and-lazy-evaluation-in-ocaml.md
git_blob: 2d305ac86d9c4e079a18a9cb21add490b8c1139e
keywords: ["lazy evaluation", "streams", "OCaml", "memoization", "concatenation", "suspensions", "reverse"]
principles: ["Defer each piece until it is needed and retain its result so later consumers share the cost of producing it."]
---

# Streams and Lazy Evaluation in OCaml

An OCaml stream delays computing its tail until someone requests it. Remembering a forced result lets later consumers share the work. Stream operations illustrate which parts of a sequence can be produced incrementally.
