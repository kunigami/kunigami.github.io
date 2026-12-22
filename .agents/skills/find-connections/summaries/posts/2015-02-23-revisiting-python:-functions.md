---
source: blog/_posts/2015-02-23-revisiting-python:-functions.md
git_blob: 3ecf2676cd574011b1ef8fef7813d417974184d9
schema_version: 2
keywords: ["Python", "generators", "yield", "closures", "partial application", "functools", "argument unpacking", "itertools"]
principles: ["Saving a computation's position between results lets the consumer set the pace and stop before the rest is computed."]
mechanisms: ["Yielding suspends a function while keeping the state needed for the next request."]
methodology: ["Compare generator functions, higher-order operations and partial application by rewriting small examples."]
analogies: []
trade_offs: []
themes: []
personal_reflections: []
related_works: ["Revisiting Python: Basic Types", "Introduction to the R language for programmers"]
---

# Revisiting Python: Functions

Python functions capture surrounding bindings and can be passed to other functions. Generators suspend execution to produce one result at a time. Map, filter, reduce and partial application offer ways to combine or specialize operations.
