---
source: blog/_posts/2019-06-10-von-neumann-architecture.md
git_blob: 27ceb0955bd6df47fbc8aa2bccb071ec57d6cc8a
schema_version: 2
keywords: ["stored-program computer", "von Neumann bottleneck", "EDVAC", "memory bandwidth", "CPU", "computer architecture"]
principles: ["Faster processing yields diminishing returns when moving inputs to the processor takes most of the time."]
mechanisms: ["Instructions and data travel between memory and the unit performing operations."]
methodology: ["Compare historical design assumptions with changes in processor speed and memory bandwidth."]
analogies: ["The historical design compares input, processing and output with sensory, associative and motor neurons."]
trade_offs: []
themes: ["Representation of instructions as data", "Limits imposed by communication"]
personal_reflections: ["A distinction between internal and external storage recalled the modern choice between RAM and disk."]
related_works: []
---

# Von Neumann Architecture

The stored-program computer keeps instructions and data in memory. The history of the von Neumann architecture leads to a modern constraint on performance. Faster processors can sit idle when data cannot move to them quickly enough.
