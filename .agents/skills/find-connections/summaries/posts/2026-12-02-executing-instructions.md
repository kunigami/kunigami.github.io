---
source: blog/_posts/2026-12-02-executing-instructions.md
git_blob: 4cc7d07490dd053b5678a0e77297340cfc1a96ae
keywords: ["CPU pipeline", "ELF", "virtual memory", "TLB", "page cache", "instruction cache", "instruction scheduling", "JIT compilation", "shared binaries"]
principles: ["Separate address spaces can share physical copies of unchanged instructions.", "Breaking execution into stages lets work on several instructions overlap."]
---

# Executing Instructions

Following an instruction from a Linux executable through virtual address translation, page caching and the CPU pipeline connects loading to fetching, decoding and scheduling. Multiple processes can share physical code pages while maintaining separate address spaces.
