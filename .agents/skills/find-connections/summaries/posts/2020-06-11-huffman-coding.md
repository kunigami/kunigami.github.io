---
source: blog/_posts/2020-06-11-huffman-coding.md
git_blob: 3fc02ca916a7bb77ef6b6245385ec1c425bad221
schema_version: 2
keywords: ["Huffman coding", "prefix-free codes", "entropy", "greedy algorithms", "variable-length encoding", "symbol frequencies", "priority queues", "Claude Shannon"]
principles: ["Use observed frequencies to make common cases cheaper, accepting higher costs for rare cases to reduce the average.", "When no complete code begins another, the decoder can recognize boundaries without separators.", "A longer unit can capture more regularity while increasing the number of patterns a decoder must know."]
mechanisms: ["Repeatedly replace the two lightest subtrees with a single parent. Path length determines the bits each symbol costs."]
methodology: ["Compare the character and word encodings of a text against its entropy and justify the greedy choice using an exchange argument."]
analogies: []
trade_offs: ["Grouping symbols can improve compression at the expense of a bigger codebook."]
themes: []
personal_reflections: []
related_works: []
---

# Huffman Coding

Huffman coding uses observed symbol frequencies to make frequent cases cheaper. Common symbols get shorter codes at the expense of rare ones. Greedily merging the least frequent symbols produces a prefix-free tree whose average length can be compared with entropy.
