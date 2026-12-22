---
source: blog/_posts/2021-03-06-boyer-moore-vote-algorithm.md
git_blob: 9b9aee058bda4a1ffc0a7d8beaa9f29b7c3632a2
schema_version: 2
keywords: ["Boyer–Moore majority vote", "Misra–Gries", "heavy hitters", "streaming algorithms", "cancellation", "soccer analogy"]
principles: ["Discarding groups of distinct choices cannot eliminate a choice whose share exceeds the fraction it could lose in each group."]
mechanisms: ["Pairs of distinct votes cancel. A surviving candidate may still require a verification pass."]
methodology: ["Develop intuition for cancellation with a soccer example before generalizing from a majority to smaller frequency thresholds."]
analogies: []
trade_offs: ["A small candidate set saves memory but does not by itself certify exact frequencies."]
themes: []
personal_reflections: []
related_works: []
---

# Boyer–Moore Majority Vote Algorithm

Canceling pairs of different votes cannot eliminate a strict majority. A soccer analogy explains the Boyer–Moore candidate counter. Keeping several counters extends the idea to values above smaller frequency thresholds in the Misra–Gries algorithm.
