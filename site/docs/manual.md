---
title: Manual
slug: /manual/overview
description: A guided tour of Chloro, currently being revised for the current compiler.
---

import LinkList from "@site/src/components/LinkList";

# Manual

:::info[Work in progress]
The manual is being rewritten to match the current compiler, syntax, and standard library. Until the new chapters land, the specification and guides below are kept up to date.
:::

The manual will walk through Chloro in prose and extended examples for programmers coming from C. If you want exact rules or API signatures today, start here:

## Where to read now

<LinkList
  items={[
    {
      to: "/docs/getting-started",
      title: "Getting Started",
      description: "Build the compiler from source and compile your first Chloro file or project.",
    },
    {
      to: "/docs/spec/overview",
      title: "Language Specification",
      description: "Concise syntax, semantics, and known limitations across all 11 chapters.",
    },
    {
      to: "/docs/stdlib",
      title: "Standard Library",
      description: "Reference for every public module, type, and function in lib/std.",
    },
    {
      to: "/docs/getting-started/status",
      title: "Project Status",
      description: "What works in the compiler today, what is partial, and what is still changing.",
    },
  ]}
/>
