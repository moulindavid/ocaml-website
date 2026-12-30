---
title: What Does It Mean for Two Texts to Be Close?
date: 2026-12-29
tags:
  - ai
  - search
  - embeddings
---

The first thing that comes to mind is your everyday (maybe less so today) `Ctrl+F`. It looks for an exact sequence of characters, and if you feel a bit wild, you can throw in case-insensitive search.

The second thing I think of is fuzzy search. One way to do it is with **edit distance**: what is the lowest cost of turning one string into the other? Depending on the matcher, the allowed edits might include insertions, deletions, substitutions, or transpositions. The available operations and their costs can vary.

In more complex cases, closeness is harder to define. The [Nomic Embed paper](https://arxiv.org/abs/2402.01613) gives this example:

> **Query:** “What is the capital of France?”
>
> 1. “What is the name of the capital city of France?”
> 2. “Paris is the capital of France.”

If we want a passage that answers the question, the second is the better match. If we want the closest match in meaning to the question itself, the first is better.

This brings us to **embedding-based search**. An embedding model turns each text into a vector, and the search compares those vectors. The math tells us which vectors are close; the training determines what that closeness tends to capture.

But how and why would the vector for “Paris is the capital of France” end up closer to the question than the vector for the paraphrased question?

Let’s use this as a toy training example. The question is “What is the capital of France?”, the paired passage is “Paris is the capital of France,” and the competing passage is the paraphrased question.

The model turns the query and the two passages into three vectors

```text
search_query: What is the capital of France?                     → q
search_document: What is the name of the capital city of France?  → d₁
search_document: Paris is the capital of France.                 → d₂
```

We get two scores by comparing `q` with `d₁` and `q` with `d₂`. We use **cosine similarity**, which measures how much two vectors point in the same direction, regardless of their length.

What if the paraphrase scores 0.80 and the answer scores 0.60? The paraphrase would rank first. Cosine similarity did its job. The **training loss** tells us this ranking is worse for the task. The loss gets smaller when the paired passage scores better relative to its competitors. The optimizer uses that loss to adjust the model’s weights, so it can produce different vectors the next time it sees those texts.
