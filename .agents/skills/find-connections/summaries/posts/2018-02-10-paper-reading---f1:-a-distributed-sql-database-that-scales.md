---
source: blog/_posts/2018-02-10-paper-reading---f1:-a-distributed-sql-database-that-scales.md
git_blob: 10372d4af7f099d2d8ae3746e64f7e19b8de5f9f
schema_version: 2
keywords: ["Google F1", "Spanner", "AdWords", "MySQL sharding", "hierarchical schema", "optimistic transactions", "snapshot transactions", "distributed SQL"]
principles: ["Grouping records that are usually accessed together saves remote trips, at the cost of making the physical layout depend on expected queries.", "A rough correspondence between familiar and unfamiliar systems can reveal architecture even when individual pieces differ."]
mechanisms: ["Store child rows near their parent to reduce remote access during joins."]
methodology: []
analogies: ["The author interprets the name F1 as a genetic hybrid of relational and distributed storage ideas.", "Mapping Colossus to HDFS and F1 to Hive helps compare the roles of storage and SQL layers across two ecosystems, with no obvious equivalent for every component."]
trade_offs: ["Choosing an efficient layout for one access pattern can make other queries cross more machines."]
themes: []
personal_reflections: []
related_works: []
---

# [Paper] F1: A Distributed SQL Database That Scales

Google moved AdWords from manually sharded MySQL to F1, a SQL layer over Spanner. Clustering a customer's campaigns with the customer keeps related records close. Distributed reads and writes change which access patterns are affordable for clients.
