---
source: blog/_posts/2025-12-20-complex-systems.md
git_blob: f455dcbaac95d7378cb210038b5bdc7fd1f8fa57
schema_version: 2
keywords: ["complex systems", "feedback loops", "autoscaling", "memory backpressure", "Donella Meadows", "robopsychology", "observability", "human body"]
principles: ["Several automatic responses to the same signal can mask the original cause or work against one another.", "Understanding each component separately may leave their collective behavior hard to predict.", "Extra capacity cannot help a workload concentrated on a few fixed owners.", "Speeding up a producer can overwhelm its dependencies and lower overall throughput."]
mechanisms: []
methodology: ["Follow a local performance change through downstream dependencies and automatic control loops."]
analogies: ["Diagnosing a distributed job and understanding the human body both depend on what can be observed, with far fewer probes available in the body."]
trade_offs: ["Backpressure can protect memory while obscuring the original bottleneck."]
themes: ["Emergence and feedback", "Limits of causal inference"]
personal_reflections: []
related_works: ["Centralizing Thoughts", "Thinking In Systems", "The Body", "I, Robot"]
---

# On Complex Systems

Memory backpressure and autoscaling can react to the same symptoms and obscure a performance problem's cause. Feedback loops make a system of individually understandable components hard to predict. The essay draws parallels with the human body and Asimov's robopsychology.
