---
source: blog/_posts/2022-02-12-jupyter-architecture.md
git_blob: bbdd09e90ed5fc1a710e0b39edfb1a782ff10d9f
schema_version: 2
keywords: ["JupyterLab", "IPython", "kernels", "notebook server", "ZeroMQ", "WebSockets", "execution requests", "interrupts"]
principles: ["Giving control messages an independent route lets a client interrupt work even when the main computation is busy."]
mechanisms: ["Separate channels carry execution, output and control messages."]
methodology: ["Follow a notebook action from the browser through the server to the kernel and back."]
analogies: []
trade_offs: []
themes: []
personal_reflections: ["Using notebooks for posts and working on a related system prompted the investigation."]
related_works: ["Network Sockets"]
---

# Jupyter Architecture

Jupyter separates a notebook's interface, document, server and language kernel. Following execution requests and display results across communication channels explains how an interactive session can keep responding to control messages during a computation.
