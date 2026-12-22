---
source: blog/_posts/2025-04-25-shared-libraries.md
git_blob: b5f5a320bd418387c966b382fba8a253145e4c5e
schema_version: 2
keywords: ["shared libraries", "dynamic linking", "static linking", "symbol resolution", "ELF", "ABI compatibility", "ChatGPT"]
principles: ["Replacing a shared component independently requires preserving the assumptions already built into its clients, even those invisible in their source code."]
mechanisms: []
methodology: ["Follow a dependency from linking through loading and symbol lookup."]
analogies: []
trade_offs: ["Sharing compiled code saves space but adds indirection and requires compatible interfaces."]
themes: []
personal_reflections: ["The cost of resolving symbols and the extra indirection surprised the blogger."]
related_works: ["ELF: Executable and Linkable Format", "Local Inter-Process Communication", "Function Objects in C++"]
---

# Shared Libraries

Static and dynamic linking resolve dependencies at different times. Following Linux's loader through dependent shared objects explains how it finds symbols. Examples of binary incompatibility show why an interface can appear unchanged in source and still break compiled clients.
