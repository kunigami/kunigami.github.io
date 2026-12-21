---
source: blog/_posts/2021-07-02-namespace-jail.md
git_blob: c114413a869b0083206d41ac2aaf4033f0a86e42
keywords: ["Linux namespaces", "user isolation", "mount namespaces", "UID mapping", "process synchronization", "C++"]
principles: ["Identifiers can have different meanings inside and outside an isolated environment. Coordinating initialization prevents use before the mapping is ready."]
---

# Namespace Jailing

Linux namespaces give processes distinct views of resources and identities. A C++ example of an isolated shell highlights the distinction between user IDs inside and outside a namespace and the need to coordinate parent and child during setup.
