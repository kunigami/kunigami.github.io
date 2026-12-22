---
source: blog/_posts/2020-02-02-python-coroutines.md
git_blob: 039ef3b684c93d79c0075398b86c9adf8f7e49b7
schema_version: 2
keywords: ["Python", "coroutines", "generators", "yield from", "asyncio", "cooperative scheduling", "trampolining", "David Beazley"]
principles: ["Explicit suspension points let a scheduler give another task time to run while the first waits for input.", "A component can pass control to another computation without losing its own place."]
mechanisms: []
methodology: ["Build from generators and event handling toward a cooperative task scheduler."]
analogies: ["A scheduler that resumes suspended generators plays a role similar to an operating system scheduling tasks."]
trade_offs: []
themes: []
personal_reflections: []
related_works: ["Async Functions in JavaScript"]
---

# Python Coroutines

Python generators can receive values as well as yield them. Pipelines, event handlers and David Beazley's task scheduler demonstrate cooperative multitasking. Delegation through yield from leads to async, await and asyncio.
