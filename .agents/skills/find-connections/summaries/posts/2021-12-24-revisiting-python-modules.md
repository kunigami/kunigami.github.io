---
source: blog/_posts/2021-12-24-revisiting-python-modules.md
git_blob: 8885ced22a93d37254fd973540665e4861cbcd77
keywords: ["Python", "import cache", "sys.modules", "relative imports", "lazy loading", "packages", "import time"]
principles: ["Deferring initialization removes work from startup but shifts its cost to the first user who needs the result."]
---

# Revisiting Python: Modules

Python represents imported modules as objects and caches them for reuse. Inspecting module names, package paths and import timing helps explain relative imports and how lazy loading can defer expensive initialization.
