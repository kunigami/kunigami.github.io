---
source: blog/_posts/2015-03-08-revisiting-python:-object-oriented-programming.md
git_blob: 19e2f94bafca3e2fc26fe5fe13bf3ca73f582950
schema_version: 2
keywords: ["Python", "method resolution order", "descriptors", "inheritance", "decorators", "callable objects", "staticmethod", "classmethod"]
principles: ["Intercepting access or invocation at a common boundary can add behavior to many objects without changing each caller."]
mechanisms: ["Descriptors customize attribute access while decorators wrap definitions."]
methodology: []
analogies: ["A class attribute resembles a static member in C++. An instance can shadow the shared value."]
trade_offs: []
themes: ["Inheritance and protocol-based behavior"]
personal_reflections: []
related_works: ["Revisiting Python: Functions"]
---

# Revisiting Python: Object Oriented Programming

Attribute access in Python depends on inheritance order and descriptors. Methods, callable objects and decorators illustrate how ordinary objects can participate in function calls or alter behavior without changing the original function.
