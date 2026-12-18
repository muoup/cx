---
title: Build System
description: Quick start for Chloro projects; see the Build System specification for full chl.lua reference.
---

# Build System

Initialize, build, and run a Chloro project with `chloro`:

```bash
chloro init my_project
cd my_project
chloro build
chloro run
```

For the full `chl.lua` reference — packages, profiles, targets (`executable`, `ffi-lib`, `core-adapter`), libraries, and freestanding flags — see the [Build System specification](../spec/build-system.md). For generating and linking C headers, see [Libraries and C Interop](./c-interop.md).
