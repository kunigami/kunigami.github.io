---
source: blog/_posts/2020-02-02-python-coroutines.md
git_blob: 039ef3b684c93d79c0075398b86c9adf8f7e49b7
keywords: ["Python", "coroutines", "generators", "yield from", "asyncio", "cooperative scheduling", "trampolining", "David Beazley"]
principles: ["Explicit suspension points let a scheduler give another task time to run while the first waits for input."]
---

# Python Coroutines

Python generators can receive values as well as yield them. Pipelines, event handlers and David Beazley's task scheduler demonstrate cooperative multitasking. Delegation through yield from leads to async, await and asyncio.
