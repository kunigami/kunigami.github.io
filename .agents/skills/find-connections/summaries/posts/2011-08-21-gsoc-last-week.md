---
source: blog/_posts/2011-08-21-gsoc-last-week.md
git_blob: 1bfa9ca42e3bff17a06a32b7e2631b0b73331482
schema_version: 2
keywords: ["GSoC", "BRL-CAD", "Subversion", "svn:externals", "line endings", "portability", "dependencies"]
principles: ["Recording platform conventions and dependencies with the project reduces the hidden setup knowledge needed to build it elsewhere."]
mechanisms: ["An SVN external records where to fetch a dependency alongside the project."]
methodology: []
analogies: []
trade_offs: []
themes: ["Portability and reproducibility"]
personal_reflections: ["The end of the program arrived while the blogger still saw unfinished work, including documentation."]
related_works: []
---

# Google Summer of Code - Last Week

Wrapping up the BRL-CAD project turns up portability problems. Subversion properties handle different line endings across operating systems, and external dependencies complicate making a development checkout usable by someone else.
