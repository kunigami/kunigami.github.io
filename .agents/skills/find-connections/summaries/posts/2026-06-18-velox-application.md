---
source: blog/_posts/2026-06-18-velox-application.md
git_blob: 1c85c79ecea2682784c5579da598622c5eed90bb
schema_version: 2
keywords: ["Velox", "query plans", "connectors", "CSV", "splits", "drivers", "parallel execution", "Folly futures", "Presto"]
principles: ["Separating a description of the work from the mechanism that drives it allows the same plan to run serially or across several workers."]
mechanisms: []
methodology: ["Build a small working application and trace the journey from a logical plan to a task producing data."]
analogies: []
trade_offs: []
themes: ["Separating plans from execution"]
personal_reflections: ["The need for explicit registration raised questions about the division of responsibilities in the API."]
related_works: ["Velox: The Vector", "Folly Executors", "FlumeJava", "Resilient Distributed Datasets", "Folly Futures"]
---

# Velox: A Simple Application

A small Velox application reads CSV splits, evaluates expressions and writes results through connectors. Building a plan fragment and running a task shows how control moves from a main thread pulling batches to parallel execution with Folly executors and futures.
