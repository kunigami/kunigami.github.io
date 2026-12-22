---
source: blog/_posts/2015-08-07-notes-on-zookeeper.md
git_blob: 4ab63f597be3cec317ecd4fea9a1220bd936a6eb
schema_version: 2
keywords: ["ZooKeeper", "znodes", "ephemeral nodes", "watches", "leader election", "distributed locks", "barriers", "Curator"]
principles: ["An entry that disappears with its owner's session lets other participants detect a vacancy without a separate release message.", "Watching a predecessor can avoid waking every contender when ownership changes."]
mechanisms: ["Ephemeral nodes disappear with a session. Sequential names establish order."]
methodology: []
analogies: ["A queue and a lock both use an ordered set of child nodes to decide whose turn comes next."]
trade_offs: []
themes: []
personal_reflections: []
related_works: ["The Paxos Protocol"]
---

# Notes on Zookeeper

ZooKeeper offers a shared hierarchy of nodes with ordering and consistency guarantees. Temporary and sequential entries help implement higher-level coordination such as distributed queues. The Curator library packages common coordination recipes.
