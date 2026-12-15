---
title: References
description: Reference parameters, returns and borrowed pointers.
---

# References

## References

```chl
int& pick(int& value) => value;

int example() {
    int value = 1;
    pick(value) = 2;
    auto copy = pick(value);
    return copy;
}
```

`T&` binds to an object. Assignment through an initialized reference writes its referent. A reference parameter can bind to an argument, and a reference result can designate the original object.

:::caution[Compiler behavior]
Local variables and stored fields of reference type are rejected. Use a `ref*` pointer when a borrow must be stored.
:::

## Pointers

```chl
struct State { int value; };
int update(State ref* state) safe {
    state->value = 9;
    return (*state).value;
}
```

In Chloro source, `&object` forms a `ref*` pointer. `T ref*` is a borrowed pointer type and can weaken to `T*`. Pointer arithmetic on a `ref*` produces a raw pointer. `nonnull*` expresses a non-null pointer type.

```chl
int value = 1;
int ref* borrowed = &value;
int* raw = borrowed;
```

Reference binding in patterns is described in [patterns](patterns.md).
