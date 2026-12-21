---
source: blog/_posts/2026-06-01-velox-vectors.md
git_blob: af2ac55f967bf3a1c4435525d9a3509ec45d5f4e
keywords: ["Velox", "columnar storage", "dictionary encoding", "RLE", "FlatVector", "nullability", "selectivity", "Presto"]
principles: ["Represent repeated values once and use references to recover their positions.", "Keeping selection separate from missingness distinguishes values to skip from values that do not exist."]
---

# Velox: The Vector

Velox represents columns as vectors with flat, constant, dictionary and nested encodings. Indirection avoids duplicating values. Selection and null masks let operators distinguish which rows need processing from which rows have missing values.
