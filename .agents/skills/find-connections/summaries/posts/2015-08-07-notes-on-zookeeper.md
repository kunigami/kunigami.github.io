---
source: blog/_posts/2015-08-07-notes-on-zookeeper.md
git_blob: 4ab63f597be3cec317ecd4fea9a1220bd936a6eb
keywords: ["ZooKeeper", "znodes", "ephemeral nodes", "watches", "leader election", "distributed locks", "barriers", "Curator"]
principles: ["An entry that disappears with its owner's session lets other participants detect a vacancy without a separate release message."]
---

# Notes on Zookeeper

ZooKeeper offers a shared hierarchy of nodes with ordering and consistency guarantees. Temporary and sequential entries help implement higher-level coordination such as distributed queues. The Curator library packages common coordination recipes.
