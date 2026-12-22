---
source: blog/_posts/2011-07-24-multithread-osl-shader.md
git_blob: 673d21b2a6e5939f594ef97e8144182efecb0eee
schema_version: 2
keywords: ["pthreads", "thread-local storage", "ThreadInfo", "semaphore", "lock contention", "QueryColor", "BRL-CAD"]
principles: ["Giving workers private scratch space lets them execute the expensive part concurrently without waiting for a shared lock."]
mechanisms: ["A stable per-thread address identifies which state to use even when initialization occurs late."]
methodology: ["Compare a semaphore around shared work with separate rendering state per thread."]
analogies: []
trade_offs: ["Serialization simplifies correctness but removes parallelism from the expensive operation."]
themes: []
personal_reflections: []
related_works: []
---

# Multithread OSL Shader

A semaphore fixed concurrent rendering errors but serialized most of the work. Associating each BRL-CAD worker with its own OSL ThreadInfo lets threads shade independently, using a stable memory address to identify the worker.
