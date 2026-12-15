---
title: Language specification
description: Syntax and semantics for readers familiar with C.
---

import ChapterList from "@site/src/components/ChapterList";

# Language specification

Notes marked **Compiler behavior** describe limitations and surprising cases in the current compiler.

<ChapterList />

## Syntax

```chl
comptime type Box(type T) => struct { T value; };
enum union Result { ok :: int, error };

auto increment(int value) -> int => value + 1;

int read(Result result) {
    return match (result) {
        ok(auto value) => value,
        error() => 0,
    };
}
```
