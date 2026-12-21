---
source: blog/_posts/2016-08-04-web-workers.md
git_blob: 796e2da97bb40227a5b144fc5c6906395e8704a3
keywords: ["Web Workers", "JavaScript", "postMessage", "structured cloning", "transferable objects", "ArrayBuffer", "main thread"]
principles: ["Giving up access to a buffer when handing it off lets another worker use it without copying the data."]
---

# Web Workers

Web Workers move computation off the browser's main thread. Messages normally copy data, but transferring ownership of an ArrayBuffer avoids the copy at the cost of giving up access on the sending side.
