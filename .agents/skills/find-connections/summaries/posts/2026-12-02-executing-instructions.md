---
source: blog/_posts/2026-12-02-executing-instructions.md
git_blob: 4cc7d07490dd053b5678a0e77297340cfc1a96ae
schema_version: 2
keywords: ["CPU pipeline", "ELF", "virtual memory", "TLB", "page cache", "instruction cache", "instruction scheduling", "JIT compilation", "shared binaries"]
principles: ["Separate address spaces can share physical copies of unchanged instructions.", "Breaking execution into stages lets work on several instructions overlap."]
mechanisms: ["The page cache can supply the same physical code page to processes with separate address spaces."]
methodology: ["Follow a compiled instruction from a file mapping through address translation and the processor pipeline."]
analogies: []
trade_offs: ["Sharing through dynamic libraries reduces duplication at the cost of additional lookup work."]
themes: []
personal_reflections: []
related_works: ["ELF: Executable and Linkable Format", "Linux Memory Reclamation", "Shared Libraries", "CPU Cache", "Folly F14 Map", "Linux Filesystems Overview", "Von Neumann Architecture", "Function Objects in C++", "Notes on JavaScript Interpreters", "Getting Started with LLVM Core Libraries"]
---

# Executing Instructions

Following an instruction from a Linux executable through virtual address translation, page caching and the CPU pipeline connects loading to fetching, decoding and scheduling. Multiple processes can share physical code pages while maintaining separate address spaces.
