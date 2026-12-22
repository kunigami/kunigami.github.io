---
source: blog/_posts/2015-02-20-revisiting-python:-basic-types.md
git_blob: f9c07d27e26a29de7e562a633415b526086b4f84
schema_version: 2
keywords: ["Python", "iterator protocol", "sequences", "memoryview", "buffer protocol", "context managers", "dictionaries"]
principles: ["A view can give several consumers access to the same bytes without paying for a copy.", "Pair cleanup with leaving a scope so it also runs after an error."]
mechanisms: ["A memory view accesses an underlying buffer directly. A context manager pairs setup with cleanup."]
methodology: []
analogies: []
trade_offs: []
themes: ["Resource lifetime", "Shared storage"]
personal_reflections: ["A Python project exposed gaps in the blogger's knowledge of basic types."]
related_works: []
---

# Revisiting Python: Basic Types

Revisiting Python's built-in types reveals the protocols behind iteration, sequences, mappings and files. Memory views let code share an existing buffer without copying, and context managers tie cleanup to leaving a block.
