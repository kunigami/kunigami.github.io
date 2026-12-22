---
source: blog/_posts/2017-01-16-domestic-server-using-raspberry-pi.md
git_blob: d97b2cb980dedd6bdb9967a76dde9d20ea4e10e2
schema_version: 2
keywords: ["Raspberry Pi", "home server", "public IP", "private IP", "port forwarding", "SSH", "router"]
principles: ["Testing from outside the local network distinguishes failures on the public route from behavior specific to clients inside it."]
mechanisms: ["Router forwarding directs a request for a public port to the machine serving the page."]
methodology: ["Set up a local web server and check its reachability separately on the LAN and from outside."]
analogies: []
trade_offs: []
themes: []
personal_reflections: []
related_works: []
---

# Domestic server using Raspberry Pi

A Raspberry Pi becomes a home server through hardware setup, operating system configuration and router port forwarding. Testing from a phone network exposes how reaching the public address from inside the home network can differ from reaching it externally.
