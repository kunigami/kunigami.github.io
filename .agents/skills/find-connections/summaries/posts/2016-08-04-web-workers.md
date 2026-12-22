---
source: blog/_posts/2016-08-04-web-workers.md
git_blob: 796e2da97bb40227a5b144fc5c6906395e8704a3
schema_version: 2
keywords: ["Web Workers", "JavaScript", "postMessage", "structured cloning", "transferable objects", "ArrayBuffer", "main thread"]
principles: ["Giving up access to a buffer when handing it off lets another worker use it without copying the data."]
mechanisms: ["A worker processes messages separately and can take ownership of a transferred buffer."]
methodology: []
analogies: []
trade_offs: ["Transferring avoids copying but prevents the sender from continuing to use that buffer."]
themes: []
personal_reflections: ["The term web workers reminded the blogger of the small creatures in Spirited Away."]
related_works: ["Spirited Away"]
---

# Web Workers

Web Workers move computation off the browser's main thread. Messages normally copy data, but transferring ownership of an ArrayBuffer avoids the copy at the cost of giving up access on the sending side.
