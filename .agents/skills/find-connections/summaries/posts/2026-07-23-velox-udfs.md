---
source: blog/_posts/2026-07-23-velox-udfs.md
git_blob: 163daf36112ea2f8dbbfc29e9132e454fbb4fa89
schema_version: 2
keywords: ["Velox", "user-defined functions", "scalar UDFs", "vector functions", "null propagation", "determinism", "policy-based design"]
principles: ["Stating how an operation treats missing or repeated inputs lets an engine safely skip work or reuse earlier results."]
mechanisms: ["Determinism permits evaluation on distinct underlying values before restoring repetition."]
methodology: ["Compare scalar and vector implementations by tracking how each handles nulls, repeated inputs and selected rows."]
analogies: []
trade_offs: ["A scalar interface simplifies writing a function while a batch interface gives control over shared work."]
themes: []
personal_reflections: []
related_works: ["Velox: The Vector", "Velox: A Simple Application", "Functors", "Function Objects in C++", "Customization Point Objects in C++", "The Visitor pattern and Vtables in C++", "FlumeJava"]
---

# Velox: UDFs

Velox can evaluate a user-defined function one value at a time or on a batch of selected rows. Declaring how null inputs behave and whether repeated inputs give identical results affects how much evaluation the engine can skip.
