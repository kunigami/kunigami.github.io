---
source: blog/_posts/2020-06-11-huffman-coding.md
git_blob: 3fc02ca916a7bb77ef6b6245385ec1c425bad221
keywords: ["Huffman coding", "prefix-free codes", "entropy", "greedy algorithms", "variable-length encoding", "symbol frequencies", "priority queues", "Claude Shannon"]
principles: ["Use observed frequencies to make common cases cheaper, accepting higher costs for rare cases to reduce the average.", "When no complete code begins another, the decoder can recognize boundaries without separators."]
---

# Huffman Coding

Huffman coding uses observed symbol frequencies to make frequent cases cheaper. Common symbols get shorter codes at the expense of rare ones. Greedily merging the least frequent symbols produces a prefix-free tree whose average length can be compared with entropy.
