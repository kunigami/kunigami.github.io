---
source: blog/_posts/2017-04-27-paper-reading---spanner:-google's-globally-distributed-database.md
git_blob: 33d96dc08faf6e05024c517f8ab28bd4e2ba13b5
schema_version: 2
keywords: ["Google Spanner", "TrueTime", "Paxos", "external consistency", "commit wait", "replication", "distributed transactions", "snapshot reads"]
principles: ["Making clock uncertainty explicit lets participants wait until competing time intervals can be ordered safely."]
mechanisms: ["The clock interface reports an uncertainty interval. A transaction can wait until its timestamp is safely in the past."]
methodology: []
analogies: []
trade_offs: ["Waiting out uncertainty adds latency in return for agreement with observable event order."]
themes: ["Ordering events across distant replicas"]
personal_reflections: []
related_works: ["The Paxos Protocol"]
---

# [Paper] Spanner: Google's Globally-Distributed Database

Google's Spanner combines replication, distributed transactions and timestamped versions. TrueTime exposes clock uncertainty as an interval. Waiting for that uncertainty to pass makes commit order consistent with real time and supports reading a past snapshot.
