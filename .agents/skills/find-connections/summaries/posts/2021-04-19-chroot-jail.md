---
source: blog/_posts/2021-04-19-chroot-jail.md
git_blob: 1a86e9d58b36b4d39a600c124317b79d70a1bb0a
schema_version: 2
keywords: ["Linux", "chroot", "filesystem isolation", "privileges", "process boundaries", "access control"]
principles: ["Changing which files a process can name leaves other kinds of authority intact, so a restricted view alone cannot guarantee isolation."]
mechanisms: []
methodology: []
analogies: []
trade_offs: []
themes: ["Scope of isolation", "The distinction between a process's view and its privileges"]
personal_reflections: []
related_works: []
---

# Chroot Jailing

Changing a process's apparent filesystem root affects how it resolves paths and which libraries it can see. The Linux example examines privileges and explains the limits of treating chroot as a security boundary.
