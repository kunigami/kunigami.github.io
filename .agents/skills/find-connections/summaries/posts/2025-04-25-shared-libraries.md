---
source: blog/_posts/2025-04-25-shared-libraries.md
git_blob: b5f5a320bd418387c966b382fba8a253145e4c5e
keywords: ["shared libraries", "dynamic linking", "static linking", "symbol resolution", "ELF", "ABI compatibility", "ChatGPT"]
principles: ["Replacing a shared component independently requires preserving the assumptions already built into its clients, even those invisible in their source code."]
---

# Shared Libraries

Static and dynamic linking resolve dependencies at different times. Following Linux's loader through dependent shared objects explains how it finds symbols. Examples of binary incompatibility show why an interface can appear unchanged in source and still break compiled clients.
