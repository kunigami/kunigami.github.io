---
source: blog/_posts/2026-01-17-book-kafka.md
git_blob: ad248d6ec4da50d2158d7989894faab927f0b77b
schema_version: 2
keywords: ["Apache Kafka", "partitioned logs", "producer", "consumer groups", "replication", "retention", "log compaction", "transactions", "offsets"]
principles: ["Saving progress together with the effects of processing prevents a retry from applying one change twice.", "Keeping only the latest value per key saves space but loses earlier history.", "A saved position only prevents duplicate effects when it agrees with what reached the destination."]
mechanisms: ["A tombstone marks a deletion so downstream consumers can remove an older value for that key."]
methodology: ["Follow a record from writer through replication, retention and indexing to the reader committing progress."]
analogies: ["Kafka represents its own bookkeeping with topics much as Unix exposes many resources through files."]
trade_offs: ["Atomic updates within one platform have limited reach when the final destination is external."]
themes: ["Coordination and recovery", "Retention and compaction"]
personal_reflections: ["Summarizing the chapters revealed common ground between distant sections on administration. The reviewer would group them together."]
related_works: ["Notes on Zookeeper", "Queues"]
---

# [Book] Kafka: The Definitive Guide

Kafka: The Definitive Guide follows data through producers, partitioned logs, replicas and consumer groups. Retention and compaction determine what history remains available for replay. Transactions coordinate writes and offsets when failures could otherwise cause duplicate processing.
