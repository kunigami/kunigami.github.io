---
source: blog/_posts/2019-12-26-python-type-hints.md
git_blob: 081827a35e27326936806ab5d6fe1f4c36339c40
keywords: ["Python", "mypy", "gradual typing", "local inference", "Union", "NoReturn", "isinstance", "cast", "generics"]
principles: ["Optional checks let a large existing system acquire guarantees incrementally. Local evidence can narrow the possibilities that later code must handle."]
---

# Python Type Hints

Mypy makes type checking incremental in existing Python projects. Local inference reduces annotation work. Unions, generics, isinstance checks and casts show how to describe flexible interfaces and narrow the possible types of a value.
