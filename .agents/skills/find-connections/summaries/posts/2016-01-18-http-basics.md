---
source: blog/_posts/2016-01-18-http-basics.md
git_blob: accbe52f17a829fa5223cb2dbdb0ca7e8f25db6a
schema_version: 2
keywords: ["HTTP", "HTTPS", "TLS", "cookies", "SPDY", "HTTP/2", "request headers", "status codes"]
principles: ["A small identifier carried across independent requests lets a service associate them with the same session.", "Sharing a connection among requests reduces repeated setup costs."]
mechanisms: ["A cookie connects otherwise separate requests. Multiplexing interleaves exchanges on one connection."]
methodology: ["Trace request and response headers before comparing protocol versions."]
analogies: []
trade_offs: []
themes: []
personal_reflections: []
related_works: ["SPDY", "Haskell Basic Networking"]
---

# HTTP Basics

Following an HTTP request and response explains methods, headers and status codes. Cookies persist state across independent requests, TLS protects the connection, and SPDY and HTTP/2 change how multiple requests share a connection.
