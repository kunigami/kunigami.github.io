---
layout: post
title: "On Connecting Ideas With AI"
tags: [opinion]
vanity: "2026-12-21-on-connecting-ideas"
excerpt_separator: <!--more-->
---

{% include blog_vars.html %}

<figure class="thumbnail_left">
  <img src="{{resources_path}}/connecting-ideas.svg" alt="Four connected nodes" />
</figure>

One way to get more juice from [studying]({{blog}}/2026/12/05/learning-in-the-age-of-ai.html) and [writing]({{blog}}/about/) posts is to make connections with posts I wrote in the [past](https://www.kuniga.me/blog/archive.html). The major benefit from this is to [remember things better]({{blog}}/2022/12/27/on-memory.html), but I also think that making connections leads to better understanding and abstractions (seeing the same thing from different perspectives).

Ever since I started using agent skills, I've been using AI to help me find connections between my posts. In this post, I'd like to share my setup and ideas on how I could become better at making connections.

<!--more-->

## Visualization

To start off, I asked Codex to build a [page]({{resources_path}}/) displaying a graph where each node is a post, and there is an edge between two nodes if there's a hyperlink between them. The color of the node is based on the broader category of the post.

<figure class="center_children">
  <img src="{{resources_path}}/connections_viz.png" alt="See caption" style="width: 600px" />
  <figcaption>Visualization for the connections between posts.</figcaption>
</figure>

I was hoping to see clusters and find out whether there were edges between nodes of different colors, which could be indicative of unusual connections (connecting different areas). This was inspired by the book [Range](https://www.kuniga.me/books/2026/10/31/range.html), which mentions that papers that cite broadly tend to be more interesting.

I excluded [retrospective posts](https://www.kuniga.me/blog/tags/#retrospective) because I usually mention all the posts I wrote in the previous year, so these links are not relevant.

## Skill

One of the things I've been trying to do for a while is to add a ["Related Posts"]({{blog}}/2022/12/27/on-memory.html) section to my posts. It was pretty time-consuming to do, so I often skipped doing this. But since the AI revolution at the end of last year and the idea of [skills](https://github.com/kunigami/kunigami.github.io/blob/master/.agents/skills/find-connections/), I've been leveraging the help of agents to find potential leads which I can review.

First, the skill creates a summary of each post and extracts relevant information. It tries to answer a few questions to decide what is relevant (Copied verbatim from the generated [skill](https://github.com/kunigami/kunigami.github.io/blob/master/.agents/skills/find-connections/)):

| Field | Questions |
|---|---|
| Summary | What is the post about? What are its main and secondary ideas? |
| Keywords | Which concepts, people, algorithms, tools and alternative names are mentioned? |
| Principles | Which ideas generalize to other domains? Under what conditions do they hold? |
| Mechanisms | How does it work? What sequence of events produces the observed result? |
| Methodology | How was the idea discovered, explained or tested? What observations were compared? |
| Analogies | What plays an equivalent role in another domain? Where does the analogy break down? |
| Trade-offs | What improves, at what cost, and for whom? |
| Themes | Which broader questions, patterns or tensions recur throughout the text? |
| Personal reflections | What surprised the author, changed their mind or inspired another project? |
| Related works | Which other works does the author discuss or compare, even without explicitly linking to them? |

This metadata / answers is stored in `.agents/skills/find-connections/summaries/posts/`. Then, when I write a new post and ask the agent to find posts related to it, it can consult that index without having to reprocess each post every time.

To make sure it doesn't work on stale information in case I modify the post, it also stores a checksum of the content. If the checksum changes, the agent can regenerate the summary. It runs this check whenever I invoke the skill.

On my end, the major contribution I can make is increasing the amount of data available to the agent.

## Data

I have a lot of drafts in private docs, but I don't feel comfortable giving third-party agents access to them. So it needs to rely on information I've made public, which means I have to write more posts to improve the chances of it finding connections.

### Atomic Posts

Writing [shorter posts](https://www.kuniga.me/blog/2026/08/15/atomic-posts.html) helps with connections in two ways: I can share more ideas sooner, and the agent can extract keywords and principles more easily.

### Naming

I'm not sure how well agents can think in abstract terms and make connections that transcend words, so I try to rely on terminology and consistent [naming]({{blog}}/2026/09/20/why-names.html) so that it the extracted keywords match. Naming can also be a forcing function for finding a good abstraction (see *Encapsulation* in [Why Do I Care About Names?]({{blog}}/2026/09/20/why-names.html)). 

### Note Taking

Instead of waiting for the right time to sit and work on drafts, I now have Google Docs for each topic I'm interested in. Whenever something pops into my mind (often when I'm trying to fall asleep), I jot it down on my phone. This is very much in the spirit of Forte's [Building a Second Brain](https://www.kuniga.me/books/2026/08/22/building-a-second-brain.html).

### Topics in Books

I've been writing and publicizing notes from [books I read](https://www.kuniga.me/books/), both fiction and nonfiction. Instead of just describing what the book talks about, I try to identify common themes that might be more generalizable and hence more easily connected.

In many nonfiction books, the topics are already organized into chapters, but in others, the structure is less clear. One example where I had to spend considerable effort extracting themes was Susan Sontag's [On Photography](https://www.kuniga.me/books/2026/11/01/on-photography.html).

Fiction is an extra challenge because the themes are often not spelled out. But trying to identify topics in fiction books actually makes the reading more rewarding. I feel like I get more out of it besides the plot (generally philosophy and the human condition).

This process also lets me identify which books are deeper and which are shallower. [Grande Sertão: Veredas](https://www.kuniga.me/books/2026/09/26/grandes-sertoes-veredas.html) is an example of the former (even though I didn't enjoy reading it!), while [Beyond the Sea](https://www.kuniga.me/books/2026/11/25/beyond-the-sea.html) is an example of the latter. I've only started doing this recently, so I don't have a lot of data points.

### Premature Posts

Despite aiming to write shorter posts, I still feel like I sometimes refrain from publishing them because I want to explore the topic in more depth or that I need to write a primer beforehand (in that spirit, I'll share more thoughts about this later!). This reduces the chance of the post seeing the light of day. This post is a case in point because I wanted to read more about "lateral thinking" before publishing it.

I'm going to try a new approach where I post whatever idea I have most fully baked and, if I find a follow-up is warranted, I post about it and link forward (I've been mostly linking backwards).

## Improving Myself

Besides leveraging AI, I'm trying to get better at making connections.

### Getting More Data

As with AI, it seems like having access to more data can be useful, which for me means being exposed to different areas and learning more broadly. The book [Range]({{books}}/2026/10/31/range.html) in fact argues that being a generalist helps with problem-solving and creativity.

The issue is that I feel like I've always been a generalist, reading somewhat widely and studying topics from different areas, but in my experience, the ROI has been low, and perhaps the success cases *Range* cites are due to selection bias.

I actually want to go in the opposite direction. I want to deepen my knowledge and [specialize]({{blog}}/2026/12/05/learning-in-the-age-of-ai.html).

### Learning

Can connecting things better be learned? In *Range*, the author cites a few techniques for making connections.

* Abstraction
* Analogy
* Cognitive flexibility (looking at a problem in different ways)
* Associative retrieval (bringing relevant knowledge to a different domain)
* Conceptual synthesis (combining ideas)

I feel like already use *associative retrieval* very often when onboarding in a new space. When I was studying [cell biology](https://www.kuniga.me/blog/2018/04/30/cell-biology-and-programming.html), I kept trying to map it to programming concepts. I even bought the book [A Computer Scientist's Guide to Cell Biology](https://www.kuniga.me/books/2021/01/01/a-computer-scientists-guide-to-cell-biology.html) in hopes it would provide better insights for me, but I remember being disappointed.

I used *analogy* recently after [switching jobs](https://www.kuniga.me/blog/2026/11/06/leaving-meta.html): I spent my first week mapping all the systems and tooling at the new place to the ones at my previous company.

On *abstraction*, the book also cites a study that found that peasants in rural Central Asia were unable to answer questions like this one:

> In the far north, where there is snow, all bears are white. Novaya Zemlya is in the far north and always has snow. What color are the bears there?

They answer that they don’t know because they have never been there! This indicates that the capacity for abstract thinking is learnable, so perhaps there's room for one to improve on this and other dimensions. There are many books I'm interested in reading, and this subject is super interesting to me because it's both practically useful and relevant to biology (neuroscience), computer science (AI), and philosophy (e.g., metaphysics and epistemology).

### Practicing

I wonder if practicing making connections makes you better at it. One of my morning routines is to do the daily puzzles from the NYT and LinkedIn! The most relevant to connections are, of course, the NYT's [Connections](https://www.nytimes.com/games/connections) and LinkedIn's [Pinpoint](https://www.linkedin.com/games/pinpoint). Connections is very challenging for me, especially when it relies on American cultural references and slang (which goes back to *Getting More Data*), and I often fail to solve it. Pinpoint is more doable, but it's one of the few LinkedIn puzzles on which I often perform below average. I think these are examples of lateral thinking or thinking outside the box, and I'd like to get better at it as well. 

For *NYT's connections*, there are a few tricks one can use to help solve the puzzles, such as considering homophones and anagrams or changing letters, especially for the harder category. So, it seems like part of finding connections can be done systematically. This is how I would like to get better at making connections: identify patterns to find patterns!

### Inline Links

There is a tension between trying to become better at making connections by practicing and leveraging AI to do it for me. As I mentioned in [On Doing Things Manually](https://www.kuniga.me/blog/2026/08/01/on-doing-things-manually.html), I learn by doing.

One mitigation is that I do the first pass from memory and keep it hidden from the agent. This way, I exercise my connection-making abilities and also have some opportunity to validate if the AI is finding everything it can.

## Conclusion

I've been wanting to write about making connections for a long time, ever since I started using skills for finding related posts. I'm finally glad to get this out of the way.

It's kind of weird to say this and perhaps dystopian, given our fear of powerful AIs replacing humans in the near future, but I find that using AI to help me remember old posts and form new associations is intellectually enriching (for lack of a better term) in a deep way.

## Related Posts

In the [Tree Ring Matching using the KMP Algorithm](https://www.kuniga.me/blog/2016/03/13/tree-ring-matching-using-the-kmp-algorithm.html) post, I describe the time I went to visit Biosphere 2 and saw the problem of matching tree rings and how it reminded me of the KMP algorithm. This was a particularly unexpected connection that Codex surfaced and that I wouldn't have thought about.

The visualization and modeling of posts and links as nodes and edges in a graph strongly remind me of [The PageRank Algorithm](https://www.kuniga.me/blog/2014/11/24/the-pagerank-algorithm.html). I actually thought about this one myself, but didn't tell the agent, so it was validating that it was able to surface this one.

In the book [Deceit, Desire and the Novel](https://www.kuniga.me/books/2022/01/01/deceit-desire-and-the-novel.html), René Girard identifies common patterns between different novels, exactly what I've started to do too. If/when I have more time to read fiction, I should probably spend some time with comparative literature.

### Analogies

Speaking of analogies, I did this when trying to learn coroutines in different languages, most recently in Rust. However, this hasn't been very successful. In [Tokio: Overview](https://www.kuniga.me/blog/2026/10/06/rust-tokio.html), I mentioned:

> Each language implements coroutines and async functions in different ways and with different semantics, so I never feel I can immediately understand them in a new language.

In the book [Code Complete 2](https://www.kuniga.me/blog/2016/06/01/review-code-complete-2.html) McConnell Suggests the use of metaphor and analogies to help find solutions and model software based on previous experiences. But as he mentioned in the book analogies can sometimes be misleading. For the longest time, I "pictured" sound waves as vibrating strings of a guitar, but when studying the [Source-Filter Model](https://www.kuniga.me/blog/2021/04/03/source-filter-model.html), I found that a Slinky is a better analog for how sound travels.
