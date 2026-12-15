---
layout: post
title: "PGO Profiling and Maximum Spanning Trees"
tags: [combinatorial optimization, compilers]
vanity: "2026-12-13-pgo-and-mst"
excerpt_separator: <!--more-->
mermaid: true
---

{% include blog_vars.html %}

<figure class="thumbnail_left">
  <img src="{{resources_path}}/cfg-mst.svg" alt="Diagram of a CFG with the MST edges in red" />
</figure>

One aspect I like about compilers and operating systems is that they often leverage [non-trivial data structures and algorithms](https://cstheory.stackexchange.com/questions/19759/core-algorithms-deployed/19773#19773). And while they might not be as theoretically advanced as those one studies in theoretical computer science, they have broad real-world applications.

Case in point, in our previous post about [Profile-Guided Optimization]({{blog}}/2026/12/10/pgo.html), I learned that LLVM uses a maximum spanning tree to reduce the overhead of profiling the code. It wasn't obvious to me how it works, so I wanted to spend some time understanding this better.

In this post, we'll study this problem.

<!--more-->

## Control-Flow Graph

We can model a program as a directed graph determined by control-flow instructions such as conditionals and loops. For the use case we're considering, the scope of this graph is a function.

Suppose we have:

```rust
fn my_function() {
    let mut t = 0;
    for (i = 0; valid(i) && i < n; i++) {
        t += work(i);
    }
    t
}
```

The generated CFG could look like this:

```mermaid
flowchart TD
    ENTRY["t = 0; i = 0"] --> VALID{"valid(i)?"}
    VALID -->|true| LIMIT{"i < n?"}
    VALID -->|false| EXIT["return t"]
    LIMIT -->|true| BODY["t += work(i); i++"]
    LIMIT -->|false| EXIT
    BODY --> VALID
```

It looks a lot like a flowchart! Each node is a set of instructions without branching. There's a directed edge from node `A` to node `B` if `B` is one of `A`'s branches.

## Profiling

Suppose we want to know how often each instruction is called. We don't need to put a counter on every instruction since instructions on the same block are executed the same number of times.

Should we count nodes instead? The problem with it is that we can't tell which branch it took. So if we have this simple "cross" flow pattern:

```mermaid
flowchart TB
    A["A: 100"]
    B["B: 100"]
    C["C: 100"]
    D["D: 100"]

    A -->|"100 / 0"| C
    A -->|"0 / 100"| D
    B -->|"0 / 100"| C
    B -->|"100 / 0"| D

    classDef default fill:#8FA8E8,stroke:#526CBA,color:#172033;
```

We cannot tell of many of `C`'s `100` units came from `A` vs. `D`, so we need to probe the edges.

But what's an edge here? It doesn't correspond to anything in the generated code. There are 3 ways we can measure how many times an edge from block `A` to `B` is executed. If `A` has only one outbound edge, we can add a probe after the last instruction. Conversely, if `B` has only one incoming edge, we can add a probe before the first instruction.

Otherwise, `A` and `B` have multiple outbound and inbound edges, respectively, so the probe needs to be aware of the branching. One way we can do this is to add an extra jump. For example, suppose our original code was:

```nasm
A:
    cmp edi, 0
    jg  B          ; if x > 0, jump to B
    jmp C          ; otherwise, jump to C
```

We can turn it into:

```nasm
    cmp edi, 0
    jg  probe_AB   ; if x > 0, jump to the new code
    jmp C

probe_AB:
    ; increment counter in memory
    add qword ptr [rip + cnt_AB], 1
    jmp B
```

An edge that requires this code is known as a **critical edge**. As we can see, critical edges are particularly expensive to probe due to the extra [jump]({{blog}}/2026/12/02/executing-instructions.html).

The term "flow" in control-flow graph feels really appropriate. We can think of each time we call this function as a flow unit. Depending on which branch of the "diamond" block we take, the corresponding flow unit goes to that edge, like liquid flowing through a set of pipes.

There's one optimization that avoids probing every single edge! Let's model this problem as a network flow first.

## Network Flows

A nice property of network flows is that the amount of flow entering an "internal" node matches the amount leaving it. Let $I_v$ be the set of nodes upstream of $v$ and $O_v$ the downstream ones, and let $w_{ij}$ be the flow on the directed edge $(i, j)$. Then we have:

$$
(1) \quad \sum_{i \in I_v} w_{iv} = \sum_{j \in O_v} w_{vj}
$$

This holds for a CFG except for the source and sink nodes because their inbound and outbound flows are zero, respectively! However, we can close the circuit by connecting them! We introduce an artificial boundary node which all sinks flow to, and which flows to each source (in a CFG, we only have a single source).

Our example would look like this (new edges shown as dotted lines):

```mermaid
flowchart TD
    OUTSIDE["Outside"] -.-> ENTRY["t = 0; i = 0"]
    ENTRY --> VALID{"valid(i)?"}
    VALID -->|true| LIMIT{"i < n?"}
    VALID -->|false| EXIT["return t"]
    LIMIT -->|true| BODY["t += work(i); i++"]
    LIMIT -->|false| EXIT
    BODY --> VALID
    EXIT -.-> OUTSIDE
```

Property $(1)$ then holds for every vertex in the graph.

## Optimization

Back to the profiling problem, if we probe each edge, the overhead will be proportional to the amount of flow through it, because for each unit we need to increment a counter. An optimization we wish to perform is to not probe every single edge, but infer some from the others.

We can associate a cost to each edge proportional to the estimate of how much flow will go through it. More precisely, if there's an edge from $u$ to $v$, we define the cost $w_{uv}$. As we've seen, *critical edges* are particularly expensive, so we weigh them more heavily (LLVM multiplies their estimate by a factor of `1,000`).

Let $G(V, E)$ be the undirected version of the CFG. Then *Theorem 1* tells us that we don't have to probe the edges of any spanning tree of $G$!

**Theorem 1.** For a directed graph satisfying equations $(1)$, we can infer the flow through the edges of a spanning tree $T$ of $G$ from the edges not in $T$.

<proof>
Let $T$ be any spanning tree of $G$. There's at least one leaf node in this tree, that is, a node with exactly one incident edge. Otherwise, each vertex would have at least 2 edges in $T$, which implies a cycle, which is a contradiction.
<br /><br />
So let $v$ be a leaf node in $T$ with exactly one edge in $T$, say $(u, v)$. Its other incident edges are not in $T$. Applying $(1)$ at $v$ gives an equation with a single unknown variable, so we can compute the flow in the corresponding directed edge, $w_{uv}$ or $w_{vu}$.
<br /><br />
Now remove $v$ from $G$. The resulting graph is connected and $T \setminus (u,v)$ has $N - 2$ edges, so it's a spanning tree of $G \setminus \curly{v}$. Thus we can repeat the argument for all vertices.
</proof>

Since profiling is proportional to the "cost" associated with each edge, the savings of not probing the edges of a tree are proportional to its cost. Thus we can compute the maximum spanning tree and avoid probing the corresponding edges!

Luckily for us, the [maximum spanning tree](https://www.kuniga.me/blog/2013/11/11/lawler-and-an-introduction-to-matroids.html) is as easy (computational complexity-wise) to compute as the minimum spanning tree: if we have an algorithm for finding a minimum spanning tree, we can just negate the costs to find the maximum one. This is not always the case for optimization problems; for example, the [longest path problem is NP-complete](https://www.kuniga.me/blog/2010/08/13/dijkstra-and-the-longest-path.html).

LLVM uses the Kruskal algorithm for this.

## Conclusion

In this post, we learned how compilers such as LLVM can use a maximum spanning tree to reduce the overhead of profiling by reducing it to a network flow problem.

This trick of adding artificial nodes and edges is very common in network flows. I recall enjoying this topic in my combinatorial optimization class and when it popped up in programming contests.

One aspect I really like about writing posts is that it makes me more likely to think about details. While re-reading what I wrote I realized I didn't know the answer to these questions: "how exactly to we probe an edge in the CFG?". This led to learning about *critical edges*; and "why not just probe nodes of the CFG?". The answer is also related to the critical edges. 

In [Learning in the age of AI]({{blog}}/2026/12/05/learning-in-the-age-of-ai.html) I mentioned this "you don't know what you don't know" being a problem with self-studying. Even though I used ChatGPT to study this topic, it didn't provide these insights upfront.

## Related Posts

A few months ago, I was studying a different variant of minimum spanning trees: [Euclidean Minimum Spanning Tree]({{blog}}/2026/08/17/euclidean-mst.html), in which we covered a lesser-known algorithm for solving it: the Borůvka algorithm.

Speaking of network flows, a long time ago I studied [Network Matrices]({{blog}}/2013/06/30/network-matrices.html) in the context of totally unimodular matrices.

[The Hungarian Algorithm]({{blog}}/2022/12/02/hungarian.html) is an example that uses artificial edges and vertices to transform assignment instances into a convenient standard form.
