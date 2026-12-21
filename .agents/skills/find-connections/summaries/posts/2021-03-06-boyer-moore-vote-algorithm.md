---
source: blog/_posts/2021-03-06-boyer-moore-vote-algorithm.md
git_blob: 9b9aee058bda4a1ffc0a7d8beaa9f29b7c3632a2
keywords: ["Boyer–Moore majority vote", "Misra–Gries", "heavy hitters", "streaming algorithms", "cancellation", "soccer analogy"]
principles: ["Discarding groups of distinct choices cannot eliminate a choice whose share exceeds the fraction it could lose in each group."]
---

# Boyer–Moore Majority Vote Algorithm

Canceling pairs of different votes cannot eliminate a strict majority. A soccer analogy explains the Boyer–Moore candidate counter. Keeping several counters extends the idea to values above smaller frequency thresholds in the Misra–Gries algorithm.
