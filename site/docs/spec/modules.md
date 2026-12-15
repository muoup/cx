---
title: Modules
description: Imports, visibility and C linkage.
---

# Modules

## Imports

```chl
import std::optional as opt;
import std::{collections::vector, optional} as std;
```

An import exposes public declarations through the module path or its alias. Grouped imports expand into leaf imports with the same alias. `as _` places imported names at the root.

```chl
opt::opt(int) value = opt::opt(int)::none();
```

## Visibility and linkage

```chl
public extern "C":
int puts(const char* text);

public:
int answer() => 42;

private:
int helper() => 1;
```

Declarations are private by default. Visibility sections apply to following declarations. `extern "C":` selects C linkage and is private by default. Includes use C linkage and inherit the current visibility.
