---
source: blog/_posts/2014-04-14-the-paxos-protocol.md
git_blob: 7f6b014caef4442ef2d59446e075a907b8b5c55b
schema_version: 2
keywords: ["Paxos", "Leslie Lamport", "consensus", "quorums", "prepare", "accept", "proposals", "fault tolerance"]
principles: ["Any two majorities overlap, so a later group can recover information about earlier commitments even if some participants are unavailable.", "Agreement on a safe outcome and eventual progress require separate arguments."]
mechanisms: ["A higher numbered proposal must respect earlier accepted values reported by a quorum."]
methodology: ["Examine failure scenarios to identify which promises a proposer must obtain before issuing a value."]
analogies: []
trade_offs: []
themes: []
personal_reflections: []
related_works: []
---

# The Paxos Protocol

Paxos uses numbered proposals and overlapping majorities to let machines agree on a single value despite failures. The prepare phase uncovers earlier commitments that constrain what a proposer can safely ask others to accept.
