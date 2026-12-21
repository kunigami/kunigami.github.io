---
source: blog/_posts/2022-02-25-data-from-mic-macos.md
git_blob: 5e210e5078ee0de1b689a389d06ca5d9958189c7
keywords: ["macOS", "Audio Queue Services", "PCM", "sample rate", "buffer reuse", "callbacks", "microphone", "C++"]
principles: ["Recycling a small set of buffers lets a continuous producer deliver data in manageable chunks without allocating fresh storage each time."]
---

# Audio Data from Microphone in MacOS

Apple's Audio Queue API delivers microphone samples in buffers through callbacks. A C++ wrapper handles audio format, buffer reuse and lifetime. Saving and plotting PCM samples provides a check before attempting real-time speech processing.
