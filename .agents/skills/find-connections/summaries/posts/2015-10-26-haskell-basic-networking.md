---
source: blog/_posts/2015-10-26-haskell-basic-networking.md
git_blob: f6f1c2f3684fc0a56cd53047d9f6f56d07d61be5
schema_version: 2
keywords: ["Haskell", "UDP", "TCP", "sockets", "getaddrinfo", "client-server", "datagrams"]
principles: ["Including a sender's address with each independent message lets a single receiver serve many clients without a connection for each."]
mechanisms: ["A datagram carries its sender's address while a connection supplies a continuing communication context."]
methodology: ["Test servers with messages from multiple clients and compare datagrams with a connected stream."]
analogies: []
trade_offs: []
themes: []
personal_reflections: []
related_works: ["Haskell Concurrent Programming"]
---

# Haskell Basic Networking

A Haskell client and server exchange UDP datagrams. Running two clients shows how a server receives messages from multiple senders. The treatment of sockets and addresses places connectionless delivery alongside TCP's connection model.
