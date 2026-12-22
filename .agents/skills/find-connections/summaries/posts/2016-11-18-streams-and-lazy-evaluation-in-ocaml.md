---
source: blog/_posts/2016-11-18-streams-and-lazy-evaluation-in-ocaml.md
git_blob: 2d305ac86d9c4e079a18a9cb21add490b8c1139e
schema_version: 2
keywords: ["lazy evaluation", "streams", "OCaml", "memoization", "concatenation", "suspensions", "reverse"]
principles: ["Defer each piece until it is needed and retain its result so later consumers share the cost of producing it.", "A finite request can be answered from an unbounded sequence."]
mechanisms: ["A lazy tail retains the result of its first evaluation for the next consumer."]
methodology: []
analogies: []
trade_offs: ["Deferral avoids work on unused elements but stores suspended computations until needed."]
themes: []
personal_reflections: []
related_works: []
---

# Streams and Lazy Evaluation in OCaml

An OCaml stream delays computing its tail until someone requests it. Remembering a forced result lets later consumers share the work. Stream operations illustrate which parts of a sequence can be produced incrementally.
