---
title: "Better `std::tuple` Indexing"
document: P2726R1
date: today
audience:
  - LEWG
author:
  - name: Zach Laine
    email: <whatwasthataddress@gmail.com>
toc: false
monofont: "DejaVu Sans Mono"

---

# Changelog

## Changes since R1

- Updated the proposal to reflect the existence of `constant_wrapper`/`cw`.
- Removed Option 2 from the proposal.

# The ergonomics of `std::tuple` can be improved

A common complaint that I hear about `std::tuple` from C++ users is that
getting the Nth value out of it is painfully verbose.  Fortunately, we now
have `std::cw`.  We can now do better.

::: tonytable
### Before
```c++
auto t = std::tuple<int, std::string>{42, "how many ..."};
assert(std::get<0>(t) == 42);
assert(std::get<1>(t) == "how many...");
```

### After
```c++
auto t = std::tuple<int, std::string>{42, "how many ..."};
assert(t[std::cw<0>] == 42);
assert(t[std::cw<1>] == "how many...");
```
:::

The expressions `std::get<0>(t)` and `t[std::cw<0>]` are semantically
identical, but the former is syntactically noisier than the latter.  All
either operation does is get a reference to the Nth element of the tuple.
`t[std::cw<0>]` expresses that more directly, especially in cases of
tuples-within-tuples (shown below).

# Proposed Design

Add an `operator[]` to `std::tuple`.

This design does not come from me.  It is the way that
[Boost.Hana](https://www.boost.org/doc/libs/1_80_0/libs/hana/doc/html/index.html)'s
tuples work.  It's been around a long time, and people really seem to like it.

In more indexing-heavy code, Boost.Hana-style concision really helps.  Say you
have a context object `ctx` that contains a large number of tuples used to
capture configury and transient state, and multiple accessors `_foo()` that
return references to tuples in `ctx`:

::: tonytable
### Before
```cpp
if (enable_caching) {
    std::get<0>(_locals(ctx)) = std::get<0>(_attrs(ctx));
    std::get<1>(_locals(ctx)) = std::get<1>(_attrs(ctx));
}
_val(ctx) = make_result(
    std::move(std::get<0>(_attrs(ctx))),
    std::move(std::get<1>(_attrs(ctx))));
```

### After
```cpp
if (enable_caching) {
    _locals(ctx)[std::cw<0>] = _attrs(ctx)[std::cw<0>];
    _locals(ctx)[std::cw<1>] = _attrs(ctx)[std::cw<1>];
}
_val(ctx) = make_result(
    std::move(_attrs(ctx)[std::cw<0>]),
    std::move(_attrs(ctx)[std::cw<1>]));
```
:::

Also, in any situation where tuples are nested, the use of the index operator
makes things much clearer:

::: tonytable
### Before
```cpp
std::get<2>(std::get<1>(t)) = 42;
```

### After
```cpp
t[std::cw<1>][std::cw<2>] = 42;
```
:::

Before is easier to misread, because Before reverses the indices in a way that
After does not.

# Implementation experience

As stated earlier, this has been implemented in Boost.Hana's tuple for years.
The implementation is straightforward, especially since all we need to do is
add a new `operator[]` that just calls `std::get()`.

# Wording

In [tuple.tuple]{.sref}, add this new member function to `tuple`:

::: add
> ```cpp
> template<class Self, @*constexpr-param*@ I>
>   constexpr decltype(auto) operator[](this Self && self, I)
>     { return std::get<I::value>(std::forward<Self>(self); }
> ```
:::
