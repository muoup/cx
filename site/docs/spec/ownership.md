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

`move` transfers a value. `@nocopy` prevents implicit copying. `@copy(value)` explicitly requests a copy when the type permits one.

## Resources

```chl
struct Resource : @nodrop { int data; };
void Resource::drop(Resource value) {
    @leak(value);
}

void use(Resource value) {
    move value |> Resource::drop();
}
```

An owned `@nodrop` value must be consumed on every exit path. A type's `drop` function is an ordinary explicit consumer. `@leak` consumes a value without releasing its resources.

```chl
struct Pair : @nodrop { Resource left; Resource right; };
void release(Pair pair) {
    @unpack(move pair) { left: left, right: right };
    move left |> Resource::drop();
    move right |> Resource::drop();
}
```

`@unpack` consumes the aggregate and binds its fields for separate consumption.

## Adoption

```chl
int source = 7;
int alias = @adopt(@unsafe(source));
alias = 9;
```

An adopted local uses the source place as its storage. The assignment changes `source`. Adoption requires an unsafe context in safe code. The source must remain valid while the adopted binding is used.

## Deferred actions

```chl
void close_later(Resource value) {
    defer Resource::drop(move value);
}
```

Deferred actions run in reverse registration order when their scope exits, including `return`, `break` and `continue`. A return value is computed before deferred actions run.
