---
source: blog/_posts/2019-07-21-content-delivery-network.md
git_blob: 9a024a308771aa339499f70dd993d98e8cb78eac
schema_version: 2
keywords: ["CDN", "edge caching", "origin server", "request routing", "cache invalidation", "privacy", "Internet exchange points"]
principles: ["Moving reusable results closer to consumers reduces travel time but makes it harder to keep copies fresh and private."]
mechanisms: ["Routing directs requests to nearby servers which can return reusable copies."]
methodology: []
analogies: []
trade_offs: ["Caching near the reader reduces delay but complicates updates and the separation of private responses."]
themes: []
personal_reflections: ["The blogger wanted to understand what Internet caching involves beyond its shorthand description."]
related_works: ["Two-factor authentication", "Consistent Hashing"]
---

# Content Delivery Network

A content delivery network caches resources near users to reduce round trips and load on the origin server. Routing directs clients to replicas. Privacy and freshness requirements constrain which responses different users can safely share.
