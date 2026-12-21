---
source: blog/_posts/2026-01-17-book-kafka.md
git_blob: ad248d6ec4da50d2158d7989894faab927f0b77b
keywords: ["Apache Kafka", "partitioned logs", "producer", "consumer groups", "replication", "retention", "log compaction", "transactions", "offsets"]
principles: ["Saving progress together with the effects of processing prevents a retry from applying one change twice.", "Keeping only the latest value per key saves space but loses earlier history."]
---

# [Book] Kafka: The Definitive Guide

Kafka: The Definitive Guide follows data through producers, partitioned logs, replicas and consumer groups. Retention and compaction determine what history remains available for replay. Transactions coordinate writes and offsets when failures could otherwise cause duplicate processing.
