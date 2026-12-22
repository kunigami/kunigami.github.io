---
source: blog/_posts/2015-06-07-notes-on-javascript-memory-profiling-in-google-chrome.md
git_blob: 9cba55e1dc6d5e9aa9f03d958baf053570b1ab75
schema_version: 2
keywords: ["V8", "Chrome DevTools", "heap snapshots", "garbage collection", "dominator", "retaining path", "retained size", "shallow size"]
principles: ["An object's own size can hide its true cost when it is the only remaining route to a large collection of other objects.", "Removing one small reference can free everything reachable only through it."]
mechanisms: []
methodology: ["Compare heap snapshots and inspect paths back to roots to find why objects remain reachable."]
analogies: ["Objects form a graph in which an indispensable route to other nodes explains retained memory."]
trade_offs: []
themes: []
personal_reflections: []
related_works: []
---

# Notes on Javascript Memory Profiling in Google Chrome

V8 treats JavaScript objects as a graph reachable from roots. An unexpected reference can retain a much larger subgraph. Chrome's heap snapshots, allocation profiles and timelines help distinguish recurring temporary allocations from objects that survive collection.
