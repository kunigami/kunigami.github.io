---
source: blog/_posts/2022-05-03-review-designing-data-intensive-applications.md
git_blob: 529879bdd2eb07d8b3657c3e26d0617543de650a
schema_version: 2
keywords: ["Martin Kleppmann", "DDIA", "replication", "partitioning", "transactions", "consistency", "batch processing", "stream processing"]
principles: ["Splitting data distributes work, while copying data improves availability. Each choice introduces a different coordination problem.", "A replica that has not caught up may give the same reader incompatible views of a changing record.", "The order in which components are upgraded matters when old and new representations must coexist.", "A timeout cannot by itself distinguish a failed machine from a delayed response."]
mechanisms: []
methodology: ["Compare storage designs and distributed guarantees by examining behavior under failures and concurrent writes."]
analogies: ["A pipeline of small MapReduce stages recalls composing specialized Unix tools."]
trade_offs: ["Keeping multiple copies improves availability at the cost of coordinating updates."]
themes: ["Reliability under partial failure", "Consistency and scale", "Data models and query patterns"]
personal_reflections: []
related_works: ["Log Structured Merge Trees", "Consistent Hashing", "Notes on Zookeeper", "The Paxos Protocol"]
---

# [Book] Designing Data Intensive Applications

Martin Kleppmann's Designing Data-Intensive Applications connects storage layouts, replication, partitioning and transactions to the guarantees applications can expect. The notes follow these questions from a single database to distributed batch and stream processing.
