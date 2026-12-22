---
source: blog/_posts/2017-08-06-lazy-rebuilding.md
git_blob: 9a5c91269e5c2da45d9cfcf9d69bff8f7c96ecd4
schema_version: 2
keywords: ["global rebuilding", "lazy rebuilding", "batched rebuilding", "Mark Overmars", "queue rotation", "Okasaki", "persistence"]
principles: ["Keep the old representation available while constructing its replacement and account for changes made before the replacement is ready."]
mechanisms: ["Serve requests from the old structure while advancing a replacement and accounting for intervening updates."]
methodology: []
analogies: []
trade_offs: ["Periodic rebuilding keeps the main operations simple but concentrates maintenance in a single pause."]
themes: []
personal_reflections: []
related_works: ["Amortization and Persistence via Lazy Evaluation", "Eliminating Amortization"]
---

# Lazy Rebuilding

Rebuilding a data structure all at once creates a latency spike. Overmars's global rebuilding keeps an old version usable while incrementally preparing a new one. Queue rotation illustrates the challenge of accommodating intervening updates and how laziness helps.
