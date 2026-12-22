---
source: blog/_posts/2015-08-22-an-interesting-php-inheritance-behavior.md
git_blob: 437e7eb94189dc3d8b97018ca9059ff9c8a9a428
schema_version: 2
keywords: ["PHP", "Hack", "private methods", "inheritance", "visibility", "method overriding", "dynamic dispatch"]
principles: ["Giving a method narrower visibility can change which implementation a call reaches even when the receiver and method name stay the same."]
mechanisms: []
methodology: ["Vary method visibility in a short inheritance example to identify which implementation runs."]
analogies: []
trade_offs: []
themes: []
personal_reflections: ["The blogger was surprised by how private methods affected the call."]
related_works: []
---

# An interesting PHP Inheritance behavior

Changing a PHP base method to private alters which implementation an inherited method invokes on a derived object. The caller's scope matters because a subclass can define another method with the same name.
