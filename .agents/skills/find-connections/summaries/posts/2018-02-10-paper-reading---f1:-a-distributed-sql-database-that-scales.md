---
source: blog/_posts/2018-02-10-paper-reading---f1:-a-distributed-sql-database-that-scales.md
git_blob: 10372d4af7f099d2d8ae3746e64f7e19b8de5f9f
keywords: ["Google F1", "Spanner", "AdWords", "MySQL sharding", "hierarchical schema", "optimistic transactions", "snapshot transactions", "distributed SQL"]
principles: ["Grouping records that are usually accessed together saves remote trips, at the cost of making the physical layout depend on expected queries."]
---

# [Paper] F1: A Distributed SQL Database That Scales

Google moved AdWords from manually sharded MySQL to F1, a SQL layer over Spanner. Clustering a customer's campaigns with the customer keeps related records close. Distributed reads and writes change which access patterns are affordable for clients.
