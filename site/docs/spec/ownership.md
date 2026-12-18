---
title: Ownership and cleanup
description: Moves, resource traits and scope exit.
---

# Ownership and cleanup

## Moves and copies

```chl
struct Owned : @nocopy { int value; };
Owned forward(Owned value) => move value;
```

`move` transfers a value. `@nocopy` prevents implicit copying. `@ownership.copy(value)` explicitly requests a copy when the type permits one.

## Type traits

Structs and tagged unions accept ownership traits after `:`:

- `@nocopy` forbids implicit copies.
- `@nodrop` requires explicit consumption on every exit path and implies `@nocopy`.
- `@unsafe_move` requires an `@unsafe` context to move values of the type.
- `@copy_traits(T1, T2, ...)` propagates the ownership traits of one or more types onto the declared aggregate (at most one `@copy_traits` attribute per declaration; traits combine monotonically).

```chl
comptime type Holder(type A, type B) => struct : @copy_traits(A, B) {
    A first;
    B second;
};
```

## Resources

```chl
struct nodrop_struct : @nodrop { int data; };
void nodrop_struct::drop(nodrop_struct value) {
    @ownership.leak(value);
}

void use(nodrop_struct value) {
    move value |> nodrop_struct::drop();
}
```

An owned `@nodrop` value must be consumed on every exit path. A type's `drop` function is an ordinary explicit consumer. `@ownership.leak` consumes a value without releasing its resources.

```chl
struct pair : @nodrop { nodrop_struct left; nodrop_struct right; };
void release(pair value) {
    @unpack(move value) { left: left, right: right };
    move left |> nodrop_struct::drop();
    move right |> nodrop_struct::drop();
}
```

`@unpack` consumes the aggregate and binds its fields for separate consumption.

## Adoption

```chl
int source = 7;
int alias = @ownership.adopt(@unsafe(source));
alias = 9;
```

An adopted local uses the source place as its storage. The assignment changes `source`. Adoption requires an unsafe context in safe code. The source must remain valid while the adopted binding is used.

## Deferred actions

```chl
void close_later(nodrop_struct value) {
    defer nodrop_struct::drop(move value);
}
```

Deferred actions run in reverse registration order when their scope exits, including `return`, `break` and `continue`. A return value is computed before deferred actions run.
