---
title: Safety and contracts
description: Safe contexts, unsafe regions and function contracts.
---

# Safety and contracts

## Safe functions

```chl
int read(int ref* pointer) safe => *pointer;

int call_external(int value) safe {
    return @unsafe(external(value));
}
```

`@unsafe(expression)` and `@unsafe { statements };` allow unsafe operations within the enclosed region. Safe code can call safe functions directly.

Raw pointer dereference and raw pointer member access require an unsafe region. Creating a raw pointer is allowed. Calling a function without `safe`, `@ownership.leak`, `@ownership.adopt` and moving an `@unsafe_move` value also require an unsafe region.

```chl
int read_borrowed(int ref* pointer) safe => *pointer;
int read_raw(int* pointer) safe => @unsafe(*pointer);
```

Pointer-to-integer, integer-to-pointer and pointer reinterpretation conversions require an unsafe region. An unchecked raw pointer cannot be converted to `ref*` in safe code.

## Contracts

```chl
int twice(int x) where pre: (x > 0), post(result): (result == x * 2) {
    return x * 2;
}
```

`pre` constrains arguments at entry. `post` constrains the result and entry parameter values. Indirect changes through pointers and references remain visible. A postcondition can omit its result binding as `post: (condition)`.

Contract predicates must be pure, even outside `safe` functions. The compiler rejects assignments, increments, decrements, moves and calls to user-defined functions unless enclosed in `@unsafe`.

:::caution[Known limitation]
Constant-false contract assertions are diagnosed during compilation. Other assertions can be checked at runtime. The current checks do not establish a general proof of all contracts.
:::
