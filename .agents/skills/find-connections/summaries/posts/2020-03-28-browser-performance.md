---
source: blog/_posts/2020-03-28-browser-performance.md
git_blob: 37e4857744365b65177c1472e6ddb578034f9c00
keywords: ["Chrome DevTools", "flame charts", "FPS", "requestAnimationFrame", "Web Workers", "WebAssembly", "WebGL", "performance measurement"]
principles: ["Measure which stage consumes the time budget before moving work elsewhere. Accelerating a small component may leave the visible delay unchanged."]
---

# Browser Performance

Browser frame rates, flame charts, request timelines and custom timing measurements reveal different bottlenecks. Scheduling work around repaints or moving it to workers, WebAssembly or the GPU helps only when it addresses the measured cost.
