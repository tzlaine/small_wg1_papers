---
title: "`std::iterator_interface`"
document: P2727R6
date: 2022-06-18
audience:
  - LEWG
  - LWG
author:
  - name: Zach Laine
    email: <whatwasthataddress@gmail.com>
toc: true
monofont: "DejaVu Sans Mono"

---

# Changelog

## Changes since R0

- Added discussion about nested typedefs in dependent-base cases.
- Added an alternate name.
- Added discussion about performance.
- Typos.

## Changes since R1

Changes recommended by the 2023-03-21 LEWG telecon review, and the subsequent
reflector discussion:

- Change how (and whether) `iterator_category` is defined.
- Disable `operator->` when the user specifies `void` for `Pointer`, or when
  `Reference` is not a language reference.
- Add support for `operator<=>`.
- Return `void` from `operator++(int)` for input iterators.

## Changes since R2

- Radically changed the implementation.  Instead of using CRTP, the template
  deduces `this`, and the formerly-hidden friends are no longer hidden.

## Changes since R3

- Wording.

## Changes since R4

- Minor pre-LWG wording fixes.  Thanks to Steve Downy for pointing them out!

## Changes since R5

- Complete re-design, based on C++29 reflection proposals.

# Motivation

## The story for everyday users writing STL iterators is not great

Writing STL iterators is surprisingly hard.  There are a lot of things that
can subtly go wrong.  It is also very tedious, which of course makes it
error-prone.

Iterators have numerous typedefs and operations, even though all the
operations of a given iterator can be implemented in terms of at most four
operations (and usually only three).  Writing all the other operations yields
very similar-looking code that is hard to review, and all but requires that
you write full-coverage tests for each iterator.

As an example, say you wanted an iterator that allowed you to iterate over
repetitions of a sequence of characters, like:

```cpp
repeated_chars_iterator first("foo", 3, 0); // 3 is the length of "foo", 0 is this iterator's position.
repeated_chars_iterator last("foo", 3, 7);  // Same as above, but now the iterator's position is 7.
std::string result;
std::copy(first, last, std::back_inserter(result));
assert(result == "foofoof");
```

Here's how you might implement it, with and without this proposal:

::: tonytable

### Before
```c++
struct repeated_chars_iterator
{
    using value_type = char;
    using difference_type = std::ptrdiff_t;
    using pointer = char const *;
    using reference = char const;
    using iterator_category =
        std::random_access_iterator_tag;

    constexpr repeated_chars_iterator() :
        first_(nullptr),
        size_(0),
        n_(0)
    {}
    constexpr repeated_chars_iterator(
        char const * first,
        difference_type size,
        difference_type n) :
        first_(first),
        size_(size),
        n_(n)
    {}

    constexpr reference operator*() const
    {
        return first_[n_ % size_];
    }

    constexpr value_type operator[](
        difference_type n) const
    {
        return first_[(n_ + n) % size_];
    }

    constexpr repeated_chars_iterator & operator++()
    {
        ++n_;
        return *this;
    }
    constexpr repeated_chars_iterator
    operator++(int)noexcept
    {
        repeated_chars_iterator retval = *this;
        ++*this;
        return retval;
    }
    constexpr repeated_chars_iterator &
    operator+=(difference_type n)
    {
        n_ += n;
        return *this;
    }

    constexpr repeated_chars_iterator & operator--()
    {
        --n_;
        return *this;
    }
    constexpr repeated_chars_iterator
    operator--(int)noexcept
    {
        repeated_chars_iterator retval = *this;
        --*this;
        return retval;
    }
    constexpr repeated_chars_iterator &
    operator-=(difference_type n)
    {
        n_ -= n;
        return *this;
    }

    friend constexpr bool operator==(
        repeated_chars_iterator lhs,
        repeated_chars_iterator rhs)
    {
        return lhs.first_ == rhs.first_ &&
            lhs.n_ == rhs.n_;
    }
    friend constexpr bool operator!=(
        repeated_chars_iterator lhs,
        repeated_chars_iterator rhs)
    {
        return !(lhs == rhs);
    }
    friend constexpr bool operator<(
        repeated_chars_iterator lhs,
        repeated_chars_iterator rhs)
    {
        return lhs.first_ == rhs.first_ &&
            lhs.n_ < rhs.n_;
    }
    friend constexpr bool operator<=(
        repeated_chars_iterator lhs,
        repeated_chars_iterator rhs)
    {
        return lhs == rhs || lhs < rhs;
    }
    friend constexpr bool operator>(
        repeated_chars_iterator lhs,
        repeated_chars_iterator rhs)
    {
        return rhs < lhs;
    }
    friend constexpr bool operator>=(
        repeated_chars_iterator lhs,
        repeated_chars_iterator rhs)
    {
        return lhs <= rhs;
    }

    friend constexpr repeated_chars_iterator
    operator+(repeated_chars_iterator lhs,
              difference_type rhs)
    {
        return lhs += rhs;
    }
    friend constexpr repeated_chars_iterator
    operator+(difference_type lhs,
              repeated_chars_iterator rhs)
    {
        return rhs += lhs;
    }
    friend constexpr repeated_chars_iterator
    operator-(repeated_chars_iterator lhs,
              difference_type rhs)
    {
        return lhs -= rhs;
    }
    friend constexpr difference_type operator-(
        repeated_chars_iterator lhs,
        repeated_chars_iterator rhs)
    {
        return lhs.n_ - rhs.n_;
    }

private:
    char const * first_;
    difference_type size_;
    difference_type n_;
};
```

### After
```c++
struct [[=boost::stl_interfaces::iterator_interface()]] repeated_chars_iterator
{
    using iterator_concept = std::random_access_iterator_tag;
    using reference = char;
    using difference_type = std::ptrdiff_t;

    constexpr repeated_chars_iterator() :
        first_(nullptr),
        size_(0),
        n_(0)
    {}
    constexpr repeated_chars_iterator(char const * first,
                                      difference_type size,
                                      difference_type n) :
        first_(first),
        size_(size),
        n_(n)
    {}

    constexpr char operator*() const
    {
        return first_[n_ % size_];
    }
    constexpr repeated_chars_iterator &
    operator+=(std::ptrdiff_t i)
    {
        n_ += i;
        return *this;
    }
    constexpr auto operator-(
        repeated_chars_iterator other) const
    {
        return n_ - other.n_;
    }

private:
    char const * first_;
    difference_type size_;
    difference_type n_;
};
```

:::

I used that motivating example in the README file for the Boost library this
proposal is based on.  One day, someone pointed out that there was a bug in
the "before" version of the iterator.  The iterator was used extensively in
yet another proposed Boost library of mine, and yet this bug was never
actually exercised that I know of.  This underscores an important point: with
very large APIs like the std iterators, one is very likely to use lots of copy
pasta, and one is very unlikely to fully test each element of the API.

I've reintroduced the bug here for funsies; see how long it takes you to find
it by inspection.

## Writing STL iterators is very useful

Some examples of useful iterators you may want to write:

- Checking iterators that do certain checks only in debug builds.
- Iterators that adapt legacy container-like types for use with STL algorithms
  and containers.
- *Ad hoc*, single-application iterators.

Because writing iterators is so much work at the moment, most of us avoid it
whenever possible.  So *ad hoc* use cases for iterators almost always go
unfulfilled.  Here's an example of one such *ad hoc* iterator use case.

Say you have two or more sequences that you want to treat as a single sequence:

```cpp
std::vector<int> a;
std::list<int> b;
```

You'd use something like the `views::concat` proposed in [@P2542R2]:

```cpp
for (auto && x : concat(a, b)) {
    // ...
}
```

That works well, as long as there exists a common reference type among the
iterators used within the `views::concat` implementation.  What if there
isn't?  What if the `value_type`s of the various ranges you pass to `concat()`
are essentially compatible, but nevertheless have no common reference type?

For example, what if I want to concatenate two ranges, one of which is a range
of `int` and the other of which is a range of:

```cpp
struct my_int
{
    my_int() = default;
    explicit my_int(int v) : value_{v} {}
    int value_;
};
```

Clearly, `std::common_reference_with<my_int, int>` is `false`.  However, if I
also had some simple way of projecting from either one to `int`, like this:

```cpp
int as_int(int i) { return i; }
int as_int(my_int i) { return i.value_; }
```

I would still expect to be able to construct some view over the concatenation
of `a` and `b` -- even if it were read-only.

This example may seem contrived, but it is not.  While implementing an
algorithm to support Unicode operations on strings, I ran in to a case in
which a certain step `S` of the algorithm required iterating over two
containers `A a` and `B b`, where `A::iterator::reference` and
`B::iterator::reference` were different enough that there was no common
reference, but `A::value_type` and `B::value_type` were similar enough that I
could just call a function (analogous to `as_int()` above) that could project
both of them to a single type.  To make matters worse, I could not even break
`S` up into the `a`-part and the `b`-part, because `S` could not consider
elements in isolation; it required examining adjacent elements in the
concatenation of `a` and `b`.

None of the views proposed for the standard has ever supported projections.  I
don't consider this a defect; it's probably the wrong kind of customization
for a general-purpose view.  So, what to do?  Write an iterator that fits this
one-off, special case, of course!  Using
[Boost.STLInterfaces](https://github.com/boostorg/stl_interfaces), I wrote
something like this iterator.  To keep all the Unicode-y bits out of our way,
I'm showing the `int`/`my_int` analogous solution.

```cpp
template<typename T, typename Proj, typename R1, typename R2>
struct [[=boost::stl_interfaces::proxy_iterator_interface]] concat_iter
{
    using iterator_concept = std::bidirectional_iterator_tag;

    using first_iterator = decltype(std::declval<R1 &>().begin());
    using second_iterator = decltype(std::declval<R2 &>().begin());
    struct end_tag{};

    concat_iter() : in_r1_(false) {}
    concat_iter(first_iterator it,
                first_iterator r1_last,
                second_iterator r2_first,
                Proj proj) :
        r1_last_(r1_last),
        it1_(it),
        r2_first_(r2_first),
        it2_(r2_first),
        proj_(proj),
        in_r1_(true)
    {
        if (it1_ == r1_last_)
            in_r1_ = false;
    }
    concat_iter(second_iterator it,
                first_iterator r1_last,
                second_iterator r2_first,
                Proj proj,
                end_tag) :
        r1_last_(r1_last),
        it1_(r1_last),
        r2_first_(r2_first),
        it2_(it),
        proj_(proj),
        in_r1_(false)
    {}

    concat_iter & operator++() noexcept
    {
        if (in_r1_) {
            assert(it1_ != r1_last_);
            ++it1_;
            if (it1_ == r1_last_)
                in_r1_ = false;
        } else {
            ++it2_;
        }
        return *this;
    }

    concat_iter & operator--() noexcept
    {
        if (!in_r1_) {
            if (it2_ == r2_first_) {
                in_r1_ = true;
                --it1_;
            } else {
                --it2_;
            }
        } else {
            --it1_;
        }
        return *this;
    }

    T operator*() const noexcept
    {
        return in_r1_ ? proj_(*it1_) : proj_(*it2_);
    }

    friend bool operator==(concat_iter lhs, concat_iter rhs)
    {
        return lhs.in_r1_ == rhs.in_r1_ &&
               (lhs.in_r1_ ?
                lhs.it1_ == rhs.it1_ : lhs.it2_ == rhs.it2_);
    }

private:
    first_iterator r1_last_;
    first_iterator it1_;
    second_iterator r2_first_;
    second_iterator it2_;
    Proj proj_;
    bool in_r1_;
};
```

That's a pleasantly low amount of code to write, and I was able to avoid
implementing most of the boilerplate bits -- the operations that need to exist
for my type to be conforming bidirectional iterator, but I which I will not
explicitly use.

In case you were wondering about the `T` template parameter, that just gets
around the need for some potentially-messy metaprogramming to determine what
`concat_iter`'s `value_type` is -- it's whatever you specify for `T`.

With the iterator in hand, it becomes trivial to construct a `concat_view`,
and a `concat()` function:

```cpp
template<typename T, typename R1, typename R2>
struct concat_view
    : std::view_interface<concat_view<T, R1, R2>>
{
    using iterator = concat_iter<T, R1, R2>;

    concat_view(iterator first, iterator last) :
        first_(first), last_(last)
    {}

    iterator begin() const noexcept { return first_; }
    iterator end() const noexcept { return last_; }

private:
    iterator first_;
    iterator last_;
};

template<typename T, typename R1, typename R2, typename Proj>
auto concat(R1 & r1, R2 & r2, Proj proj)
{
    using iterator = concat_iter<T, Proj, R1, R2>;
    return concat_view<T, R1, R2>(
        iterator(r1.begin(), r1.end(), r2.begin(), proj),
        iterator(r2.end(), r1.end(), r2.begin(), proj,
                 iterator::end_tag{}));
}
```

Finally, here it is at the point of use:

```cpp
std::vector<int> vec = { 0, 58, 48 };
std::list<my_int> list = { 80, 39 };
auto const v = concat<int>(vec, list, [](auto x) { return as_int(x); });
assert(std::ranges::find(v, 42) == v.end());
assert(std::ranges::find(v, 58) == std::next(v.begin()));
```

Some things to note here:

- The amount of boilerplate is very small.
- The total amount of code is very small.
- This abstraction allows me to concentrate on the algorithm I want to do on
  the concatenated sequence, rather than the details of dealing with boundary
  conditions between the underlying sequences, *in addition to* the algorithm
  itself.  Imagine if I had to have logic like that found in
  `concat_iter::operator++()` *intermixed* with the algorithm code.

When opportunities like this come up -- that is, opportunities to write custom
iterators -- the dominant consideration is what it costs to write an iterator.
If the cost is too high, we don't write one, and the algorithm that we would
have written in terms of the unwritten iterator becomes much more complicated
(and thus error-prone).  If the cost is low, we will start to notice
opportunities to write custom iterators in many more places.  One thing in
particular that easy-to-write iterators enable is easy-to-write views and view
adaptors.

## Iterator adaptation

Sometimes, you want to take an existing iterator and adapt it for a different
use.  Since you already have all the iterator operations defined on it, it
would be useful to simply use those, and fill in the missing ones, or perhaps
replace the ones that you want to work differently.

For example, if we wanted to make a filtering iterator for something like
`filter_view`, we could write it like this:

```cpp
template<typename Pred>
struct [[=boost::stl_interfaces::iterator_interface("it_")]] filtered_int_iterator
{
    using iterator_concept = std::forward_iterator_tag;

    filtered_int_iterator() : it_(nullptr) {}
    filtered_int_iterator(int * it, int * last, Pred pred) :
        it_(it),
        last_(last),
        pred_(std::move(pred))
    { it_ = std::find_if(it_, last_, pred_); }

    // A forward iterator based on iterator_interface usually requires
    // three user-defined operations.  since we are adapting an existing
    // iterator (an int *), we only need to define this one.  The others are
    // implemented by iterator_interface, using the underlying int *.
    filtered_int_iterator & operator++()
    {
        it_ = std::find_if(std::next(it_), last_, pred_);
        return *this;
    }

    // It is really common for iterator adaptors to have a base() member
    // function that returns the adapted iterator.
    int * base() const { return it_; }

private:
    // base_reference() is picked up by iterator_interface, and used to
    // implement any operations that you don't define above.  It's not
    // called base() so that it doesn't not collide with the base() member
    // above.
    constexpr decltype(auto) base_reference(this auto& self) noexcept
    { return self.it_; }

    int * it_;
    int * last_;
    Pred pred_;
};
```

Though this implementation is limited to `int*`, it's pretty easy to see that
you could change it to take an `Iterator` template parameter instead, and
after replacing `int*` with `Iterator` throughout, everything would "just
work".

# Rationale for the metaclass approach

Previous versions of this paper used a CRTP base and, later, a base class that
relied on deducing `this`, to introduce the members approporate for the
category of iterator specified by the user.

This latest design relies instead on metaclass-based token sequence injection
to introduce the desired members.  This provides several benefits.

## Increased deduction

First, since the class's user-written members are all defined and visible,
much of what was user-provided before can now be detected.

::: tonytable

### Previous CRTP apporach (R5)
```cpp
template<typename Pred>
struct filtered_int_iterator :
    boost::stl_interfaces::iterator_interface<
        std::forward_iterator_tag,
        int>
{
    // ...
```

## Metaclass-approach (R6)
```cpp
template<typename Pred>
struct [[=boost::stl_interfaces::iterator_interface()]] filtered_int_iterator
{
    using iterator_concept = std::forward_iterator_tag;

    // ...
```

:::

Rather than asking the user to provide template arguments for `value_type`,
`reference`, etc., they can be detected and/or deduced.  For instance,
`reference` becomes whatever `operator*` returns.  `value_type` is just
`std::remove_reference_t<reference>`, etc.  If one of these deductions is not
what the user wants, they can just provide the corresponding alias directly in
their code (e.g. `using value_type = double;`).  The only alias that cannot be
deduced is `iterator_concept`, which the user must now specify as an alias; it
was previously a template parameter to `iterator_interface`.

## Better error checking

Second, for a user iterator class `U`, the visibility of all the members means
that `iterator_interface` can actually check whether the user provided all the
operations required for their chosen category of iterator.  For instance, a
bidirectional iterator requires operators `*`, `==`, `++` (prefix), and `--`
(prefix), whereas a random access iterator requires operators `*`, `-`, and
`+=`.  With the CRTP approach, leaving out one or more of the requierd
operations would result in the usual spew of template instantiation stack
errors.  The new approach allows the implementation to produce an error like,
`"You did not provide, directly or via .base_reference(), the required operator* for bidirectional_iterator_tag."`.
That is an actual error message produced by the
[Boost.STLInterfaces](https://github.com/boostorg/stl_interfaces)
implementation of the new design.

## No more hiding member names

Third, the previous iplementation suffered from name collisions between
members defined in the derived class and members with the same name defined in
the `iterator_interface`, the base (CTRP) class.  The most common example of
this was `operator++`, which this user often provides (e.g. for a forward
iterator), and `operator++(int)`, which `iterator_interface` provides.  Those
these are different operations, they are both names `operator++`, and so the
user-provided one in the derived class hides the `iterator_interface`-provided
one.  The whole point of `iterator_interface` is to provide operations like
this, and to make the user's life easier.  However, the user had to provide
code like this as a workaround:

```cpp
    using base_type = boost::stl_interfaces::iterator_interface<
        std::forward_iterator_tag,
        int>;
    using base_type::operator++;
```

That is, the user must repeat the entire template-id of the base class, and
write a `using` delcaration using that template-id.  It's about as much code
as the user had to write to use `iterator_interface` to begin with.  This code
is also easy to forget to add, and easily drifts away from the template-id
used for the base class when the user makes changes.

As of the R6 design, this `using` declaration is unnecessary.

## No more free operator overloads

Fourth, the previous implementation was required to define free operator
overloads for operators `+`, `-`, `<=>`, `<`, `<=`, `>`, `>=`, and `==`.  They
could not be hidden friends because they had to remain templates in order for
their constraints to operate; their constraints were in terms of the
availability of certain operations, all of which were not known within the
class definition, due to the use of CRTP.  As of the R6 design, these
operations can all become hidden friends.  This reduces the disagnostic spam
when an overload of one of the operators above fails name resolution.

## No more special access mechanism

Finally, the previous revisions required `friend`ship to
`iterator_interface_access` when adapting an iterator data member.  This was
required, because most of the code using the adapted iterator (let's call it
`it_`) was not in the class that `it_` was a member of, but rather `it_` was
used in the CRTP base `iterator_interface`.  Accessing a private `it_` then
required a workaround.  Now that all the provided operations are injected
directly into the iterator class being defined, all the operations are just
normal member functions, and have full access to `it_`.

## A wrinkle

There is a slight wrinkle to the new approach, though.  The way you tell
`iterator_interface` that you want to adapt a particular iterator member is
that you pass a string literal that matches the name of the member,
e.g. `iterator_interface("it_")`.

The use of a string instead of a reflection is required because the metaclass
must be written before the class definition.  At that point, there is no `it_`
member yet to relfect.

I find this a bit clunky, but only a bit.  I think the other advantages are
well worth this nit.

# Proposed design

The proposal is to add a "metaclass"-like object that can be used in
reflection annotations to ease writing iterators, in the same way that
`std::view_interface` eases the writing of views today.

The design in this paper depends on [@P4380R1]{.title}.

## Add `proxy_arrow_result`

Next, `proxy_arrow_result`, a specialization of which is used as the default
`pointer` for proxy iterators created using the `proxy_iterator_interface`
alias template (shown a bit later).

```cpp
template<typename T>
  requires is_object_v<T>
struct proxy_arrow_result
{
  constexpr proxy_arrow_result(const T& value) noexcept(
    noexcept(T(value))) :
    value_(value)
  {}
  constexpr proxy_arrow_result(T&& value) noexcept(
    noexcept(T(std::move(value)))) :
    value_(std::move(value))
  {}

  constexpr const T* operator->() const noexcept { return &value_; }
  constexpr T* operator->() noexcept { return &value_; }

private:
  T value_;
};
```

## Add `iterator_interface` and `proxy_iterator_interface`

```cpp
struct @*iterator-alias*@ {                                   // @*exposition only*@
  std::optional<std::meta::info> alias;
  bool defined_by_user = false; // otherwise, deduced (only relevant when !!alias)

  constexpr bool operator==(@*iterator-alias*@ const &) const noexcept = default;
};

struct @*iterator-aliases*@ {                                 // @*exposition only*@
  @*iterator-alias*@ reference;
  @*iterator-alias*@ value_type;
  @*iterator-alias*@ pointer;
  @*iterator-alias*@ difference_type;
};

enum struct @*op-params*@ : unsigned int {                    // @*exposition only*@
  not_found = 0,   // type T does not contain this operator
  t = 1 << 0,      // unary; takes a T
  pre = t,         // pre-increment or pre-decrement
  t_t = 1 << 1,    // binary; takes two Ts
  n_t = 1 << 2,    // binary; takes a signed integral type and a T
  t_n = 1 << 3,    // binary; takes a T and a signed integral type
  post = 1 << 4,   // post-increment or post-decrement
  other = 1 << 5,  // takes some set of parameters not covered above
  any = 0xffffffff
};

enum struct @*member*@ { yes, no };                           // @*exposition only*@

consteval @*op-params*@ @*params-of*@(                            // @*exposition only*@
  meta::info t, meta::operators op, meta::info f, @*member*@ m) {
  auto params = parameters_of(f);
  if (params.empty() && m == @*member*@::yes) {
    return @*op-params*@::t;
  } else if (params.size() == 1u) {
    auto const first_param_type = remove_cvref(type_of(params[0]));
    bool const first_param_is_t = first_param_type == t;
    if (first_param_is_t)
      return m == @*member*@::yes ? @*op-params*@::t_t : @*op-params*@::t;
    if (type_of(params[0]) == ^^int) {
      if (op == meta::operators::op_plus_plus || op == meta::operators::op_minus_minus) {
        return @*op-params*@::post;
      }
    }
    if (is_integral_type(first_param_type) && is_signed_type(first_param_type))
      return @*op-params*@::t_n;
  } else if (params.size() == 2u) {
    auto const first_param_type = remove_cvref(type_of(params[0]));
    bool const first_param_is_t = first_param_type == t;
    auto const second_param_type = remove_cvref(type_of(params[1]));
    bool const second_param_is_t = second_param_type == t;
    if (first_param_is_t) {
      if (second_param_is_t)
        return @*op-params*@::t_t;
      if ((type_of(params[1]) == ^^int) &&
          (op == meta::operators::op_plus_plus || op == meta::operators::op_minus_minus)) {
        return @*op-params*@::post;
      }
      if (is_integral_type(second_param_type) && is_signed_type(second_param_type))
        return @*op-params*@::t_n;
    } if (second_param_is_t) {
      if (is_integral_type(first_param_type) && is_signed_type(first_param_type))
        return @*op-params*@::n_t;
    }
  }
  return @*op-params*@::other;
}

struct @*detect-decls*@ {                                     // @*exposition only*@
  consteval @*detect-decls*@(
    meta::info t, string_view adapted_name, u8string_view u8_adapted_name) :
    ops_{} {
    if (!adapted_name.empty() || !u8_adapted_name.empty()) {
      for (meta::info m:
             meta::nonstatic_data_members_of(t, meta::access_context::unchecked())) {
        if (adapted_name == identifier_of(m) || u8_adapted_name == u8identifier_of(m)) {
          adapted_ = m;
          break;
        }
      }
      if (adapted_ == meta::info()) {
        string msg = "could not find data member '";
        auto const prev_size = msg.size();
        msg.resize(prev_size + adapted_name.size() + u8_adapted_name.size());
        auto it = ranges::copy(adapted_name, msg.data() + prev_size).out;
        ranges::copy(u8_adapted_name, it);
        msg += "' to adapt";
        throw invalid_argument(msg);
      }
    }
    vector members = members_of(t, meta::access_context::unchecked());
    auto const non_aliases =
        ranges::stable_partition(members, meta::is_type_alias);
    auto const aliases = ranges::subrange(members.begin(), non_aliases.begin());
    for (meta::info f : aliases) {
      auto const id = identifier_of(f);
      if (id == "iterator_concept") {
        ic_ = dealias(f);
      } else if (id == "reference") {
        aliases_.reference = {dealias(f), true};
      } else if (id == "value_type") {
        aliases_.value_type = {dealias(f), true};
      } else if (id == "pointer") {
        aliases_.pointer = {dealias(f), true};
      } else if (id == "difference_type") {
        aliases_.difference_type = {dealias(f), true};
      }
    }
    auto const record_operator =
      [this](meta::operators op, @*op-params*@ params = @*op-params*@::other) {
        ops_[
          static_cast<int>(op) - static_cast<int>(meta::operators::op_new)
        ] |= (unsigned int)params;
      };
    for (meta::info f : non_aliases) {
      if (!is_operator_function(f) || is_special_member_function(f))
        continue;
      auto const op = operator_of(f);
      if (op == meta::operators::op_star) {
        auto params = parameters_of(f);
        if (!params.empty())
          continue;
        record_operator(op, @*params-of*@(t, op, f, @*member*@::yes));
        if (!aliases_.reference.alias)
          aliases_.reference = {return_type_of(f), false};
      } else if (op == meta::operators::op_plus || op == meta::operators::op_minus) {
        auto params = parameters_of(f);
        if (params.size() != 1u)
          continue;
        record_operator(op, @*params-of*@(t, op, f, @*member*@::yes));
        if (op == meta::operators::op_minus &&
            remove_cvref(type_of(params[0])) == t &&
            !aliases_.difference_type.alias) {
          aliases_.difference_type = {return_type_of(f), false};
        }
      } else {
        record_operator(op, @*params-of*@(t, op, f, @*member*@::yes));
      }
    }
    for (meta::info f : hidden_friends_of(t)) {
      if (!is_operator_function(f))
        continue;
      auto const op = operator_of(f);
      if (op == meta::operators::op_star) {
        auto params = parameters_of(f);
        if (params.size() != 1u || remove_cvref(type_of(params[0])) != t)
          continue;
        record_operator(op, @*params-of*@(t, op, f, @*member*@::no));
        if (!aliases_.reference.alias)
          aliases_.reference = {return_type_of(f), false};
      } else if (op == meta::operators::op_plus || op == meta::operators::op_minus) {
        auto params = parameters_of(f);
        if (params.size() != 2u)
          continue;
        record_operator(op, @*params-of*@(t, op, f, @*member*@::no));
        if (op == meta::operators::op_minus &&
            remove_cvref(type_of(params[0])) == t &&
            remove_cvref(type_of(params[1])) == t &&
            !aliases_.difference_type.alias) {
          aliases_.difference_type = {return_type_of(f), false};
        }
      } else if (op == meta::operators::op_plus_plus || op == meta::operators::op_minus_minus) {
        auto params = parameters_of(f);
        if (params.empty() || remove_cvref(type_of(params[0])) != t)
          continue;
        record_operator(op, @*params-of*@(t, op, f, @*member*@::no));
      } else {
        record_operator(op, @*params-of*@(t, op, f, @*member*@::no));
      }
    }
  }

  consteval bool operator()(meta::operators op,
                            @*op-params*@ params = @*op-params*@::any) const {
    return ops_[static_cast<int>(op) -
                static_cast<int>(meta::operators::op_new)] &
      (unsigned int)params;
  }

  constexpr @*iterator-alias*@ const& aliases() const { return aliases_; }
  constexpr meta::info iterator_concept() const { return ic_; }
  constexpr meta::info adapted() const { return adapted_; }

  consteval void gained_op(meta::operators op,
                           @*op-params*@ params = @*op-params*@::other) {
    ops_[static_cast<int>(op) -
         static_cast<int>(meta::operators::op_new)] |=
      (unsigned int)params;
  }

private:
  static_assert(static_cast<int>(meta::operators::op_new) <
        static_cast<int>(meta::operators::op_comma));
  static_assert(static_cast<int>(meta::operators::op_comma) -
        static_cast<int>(meta::operators::op_new) + 1 == 44);

  array<unsigned char, 44> ops_;
  @*iterator-alias*@ aliases_;
  meta::info ic_ = {};
  meta::info adapted_ = {};

  friend consteval void @*detect-adapted-ops*@(meta::info, @*detect-decls*@&);
};

template <typename T>
constexpr bool @*adapted-iter-can-deref*@ =                   // @*exposition only*@
  requires(T const& x) { *x; };
template <typename T>
constexpr bool @*adapted-iter-can-eq*@ =                      // @*exposition only*@
  requires(T const& x, T const& y) { { x == y } -> std::convertible_to<bool>; };
template <typename T>
constexpr bool @*adapted-iter-can-pre-incr*@ =                // @*exposition only*@
  requires(T& x) { ++x; };
template <typename T>
constexpr bool @*adapted-iter-can-pre-decr*@ =                // @*exposition only*@
  requires(T& x) { --x; };
template <typename T, typename DifferenceT>
constexpr bool @*adapted-iter-can-plus-eq*@ =                 // @*exposition only*@
  requires(T& x, DifferenceT n) { x += n; };
template<typename T, typename DifferenceT>
constexpr bool @*adapted-iter-can-subtract*@ =                // @*exposition only*@
  requires (T const& x, T const& y) {
    {x - y} -> std::convertible_to<DifferenceT>;
  };
template<typename T>
constexpr bool @*adapted-iter-can-subtract-unknown-result*@ = // @*exposition only*@
  requires (T const& x, T const& y) {
    {x - y};
  };
template<typename T>
constexpr bool @*adapted-iter-can-equals*@ =                  // @*exposition only*@
  requires (T const& x, T const& y) {
    {x == y} -> std::convertible_to<bool>;
  };
template<typename T>
constexpr bool @*adapted-iter-can-spaceship*@ =               // @*exposition only*@
  requires (T const& x, T const& y) {
    {x <=> y};
  };

template <typename T>
using @*adapted-iter-deref-result*@ =                         // @*exposition only*@
  decltype(*std::declval<T const&>());
template <typename T>
using @*adapted-iter-subtract-result*@ =                      // @*exposition only*@
  decltype(std::declval<T const&>() - std::declval<T const&>());

consteval void @*check-for-required-operators*@(              // @*exposition only*@
  meta::info ic, @*detect-decls*@ const& decls);

consteval meta::token_sequence @*iterator-interface-impl*@(   // @*exposition only*@
  meta::info ic, meta::info ref, meta::info vt,
  meta::info ptr, meta::info dt, meta::info t,
  meta::info adapted, @*detect-decls*@& has_op) {
  auto const& aliases = has_op.aliases();

  // nested types
  if (ic == ^^output_iterator_tag)
    ptr = ^^void;

  auto tokens = ^^{ public: };

  if (!aliases.reference.alias || !aliases.reference.defined_by_user)
    tokens += ^^{ using reference = $ref; };

  if (!aliases.value_type.alias || !aliases.value_type.defined_by_user)
    tokens += ^^{ using value_type = remove_const_t<$vt>; };

  if (!aliases.pointer.alias || !aliases.pointer.defined_by_user)
    tokens += ^^{ using pointer = $ptr; };

  if (!aliases.difference_type.alias || !aliases.difference_type.defined_by_user)
    tokens += ^^{ using difference_type = $dt; };

  if (is_base_of_type(^^forward_iterator_tag, ic)) {
    meta::info iter_cat;
    if (!is_reference_type(ref)) {
      iter_cat = ^^input_iterator_tag;
    } else if (is_base_of_type(^^random_access_iterator_tag, ic)) {
      iter_cat = ^^random_access_iterator_tag;
      } else if (is_base_of_type(^^bidirectional_iterator_tag, ic)) {
      iter_cat = ^^bidirectional_iterator_tag;
    } else {
      iter_cat = ^^forward_iterator_tag;
    }
    tokens += ^^{ using iterator_category = \(iter_cat); };
  }

  // operators
  bool const is_random_access = is_base_of_type(^^random_access_iterator_tag, ic);
  bool const is_bidirectional = is_base_of_type(^^bidirectional_iterator_tag, ic);

  // operators from adapted iterator
  bool const is_adapting = adapted != meta::info();
  if (is_adapting) {
    auto adapted_t = type_of(adapted);
    bool const adapted_deref =
      extract<bool>(substitute(^^@*adapted-iter-can-deref*@, {adapted_t}));
    bool const adapted_equals =
      extract<bool>(substitute(^^@*adapted-iter-can-equals*@, {adapted_t}));
    bool const adapted_spaceship =
      extract<bool>(substitute(^^@*adapted-iter-can-spaceship*@, {adapted_t}));
    bool const adapted_plus_eq =
      extract<bool>(substitute(^^@*adapted-iter-can-plus-eq*@, {adapted_t, dt}));
    bool const adapted_pre_incr =
      extract<bool>(substitute(^^@*adapted-iter-can-pre-incr*@, {adapted_t}));
    bool const adapted_pre_decr =
      extract<bool>(substitute(^^@*adapted-iter-can-pre-decr*@, {adapted_t}));
    bool const adapted_subtract =
      extract<bool>(substitute(^^@*adapted-iter-can-subtract*@, {adapted_t, dt}));

    if (adapted_deref && !has_op(meta::operators::op_star)) {
      tokens += ^^{
        constexpr decltype(auto) operator*(this auto&& self) {
          return *self.base_reference();
        }
      };
      has_op.gained_op(meta::operators::op_star);
    }
    if (adapted_plus_eq && is_random_access &&
        !has_op(meta::operators::op_plus_equals, @*op-params*@::t_n)) {
      tokens += ^^{
        constexpr $t& operator+=(difference_type n) {
          base_reference() += n;
          return *this;
        }
      };
      has_op.gained_op(meta::operators::op_plus_equals, @*op-params*@::t_n);
    }
    if (adapted_pre_incr && !is_random_access &&
        !has_op(meta::operators::op_plus_plus, @*op-params*@::pre)) {
      tokens += ^^{
        constexpr $t& operator++() {
          ++base_reference();
          return *this;
        }
      };
      has_op.gained_op(meta::operators::op_plus_plus, @*op-params*@::pre);
    }
    if (adapted_pre_decr && !is_random_access && is_bidirectional &&
        !has_op(meta::operators::op_minus_minus, @*op-params*@::pre)) {
      tokens += ^^{
        constexpr $t& operator--() {
          --base_reference();
          return *this;
        }
      };
      has_op.gained_op(meta::operators::op_minus_minus, @*op-params*@::pre);
    }
    if (adapted_subtract && is_random_access &&
        !has_op(meta::operators::op_minus, @*op-params*@::t_t)) {
      tokens += ^^{
        friend constexpr difference_type operator-($t lhs, $t rhs) {
          return static_cast<$dt>(lhs.base_reference() - rhs.base_reference());
        }
      };
      has_op.gained_op(meta::operators::op_minus, @*op-params*@::t_t);
    }
    if (adapted_equals && (ic != ^^output_iterator_tag) &&
        !has_op(meta::operators::op_equals_equals, @*op-params*@::t_t)) {
      tokens += ^^{
        friend constexpr bool operator==($t const& lhs, $t const& rhs) {
          return static_cast<bool>(lhs.base_reference() == rhs.base_reference());
        }
      };
      has_op.gained_op(meta::operators::op_equals_equals, @*op-params*@::t_t);
    }
    if (adapted_spaceship && is_random_access &&
        !has_op(meta::operators::op_spaceship, @*op-params*@::t_t)) {
      tokens += ^^{
        friend constexpr auto operator<=>($t const& lhs, $t const& rhs) {
          return lhs.base_reference() <=> rhs.base_reference();
        }
      };
      has_op.gained_op(meta::operators::op_spaceship, @*op-params*@::t_t);
    }
  }

  if ((ptr != ^^void) && is_reference_type(ref) &&
      !has_op(meta::operators::op_arrow)) {
    tokens += ^^{
      constexpr auto operator->(this auto&& self) {
        return boost::stl_interfaces::detail::make_pointer<pointer, reference>(*self);
      }
    };
  }

  if (has_op(meta::operators::op_plus_equals)) {
    if (!has_op(meta::operators::op_square_brackets, @*op-params*@::t_n)) {
      tokens += ^^{
        constexpr reference operator[](difference_type n) const {
          auto retval = *this;
          retval += n;
          return *retval;
        }
      };
    }
    if (!has_op(meta::operators::op_plus_plus, @*op-params*@::pre)) {
      tokens += ^^{
        constexpr $t& operator++() {
          return *this += difference_type(1);
        }
      };
      has_op.gained_op(meta::operators::op_plus_plus, @*op-params*@::pre);
    }
    if (!has_op(meta::operators::op_minus_minus, @*op-params*@::pre)) {
      tokens += ^^{
        constexpr $t& operator--() {
          return *this += -difference_type(1);
        }
      };
    }
    if (!has_op(meta::operators::op_minus_equals, @*op-params*@::t_n)) {
      tokens += ^^{
        constexpr $t& operator-=(difference_type n) {
          return *this += -n;
        }
      };
      has_op.gained_op(meta::operators::op_minus_minus, @*op-params*@::t_n);
    }
    if (!has_op(meta::operators::op_plus, @*op-params*@::t_n)) {
      tokens += ^^{
        friend constexpr $t operator+($t it, $t::difference_type n)
          { return it += n; }
      };
    }
    if (!has_op(meta::operators::op_plus, @*op-params*@::n_t)) {
      tokens += ^^{
        friend constexpr $t operator+($t::difference_type n, $t it)
          { return it += n; }
      };
    }
    if (!has_op(meta::operators::op_minus, @*op-params*@::t_n)) {
      tokens += ^^{
        friend constexpr $t operator-($t it, $t::difference_type n)
          { return it += -n; }
      };
    }
    if (has_op(meta::operators::op_minus) &&
        !has_op(meta::operators::op_spaceship, @*op-params*@::t_t)) {
      tokens += ^^{
        friend constexpr auto operator<=>($t lhs, $t rhs) {
          difference_type const diff = lhs - rhs;
          return diff < difference_type(0) ? strong_ordering::less :
            difference_type(0) < diff ? strong_ordering::greater :
            strong_ordering::equal;
          }
      };
    }
    if (!has_op(meta::operators::op_equals_equals, @*op-params*@::t_t)) {
      tokens += ^^{
        friend constexpr bool operator==($t lhs, $t rhs)
          { return (lhs - rhs) == 0; }
      };
    }
    if (has_op(meta::operators::op_equals_equals) &&
        !has_op(meta::operators::op_exclamation_equals, @*op-params*@::t_t)) {
      tokens += ^^{
        friend constexpr bool operator!=($t lhs, $t rhs)
          { return !(lhs == rhs); }
      };
    }
    if (has_op(meta::operators::op_minus) &&
        !has_op(meta::operators::op_less, @*op-params*@::t_t)) {
      tokens += ^^{
        friend constexpr bool operator<($t lhs, $t rhs)
          { return (lhs - rhs) < difference_type(0); }
      };
    }
    if (has_op(meta::operators::op_minus) &&
        !has_op(meta::operators::op_less_equals, @*op-params*@::t_t)) {
      tokens += ^^{
        friend constexpr bool operator<=($t lhs, $t rhs)
          { return (lhs - rhs) <= difference_type(0); }
      };
    }
    if (has_op(meta::operators::op_minus) &&
        !has_op(meta::operators::op_greater, @*op-params*@::t_t)) {
      tokens += ^^{
        friend constexpr bool operator>($t lhs, $t rhs)
          { return (lhs - rhs) > difference_type(0); }
      };
    }
    if (has_op(meta::operators::op_minus) &&
        !has_op(meta::operators::op_greater_equals, @*op-params*@::t_t)) {
      tokens += ^^{
        friend constexpr bool operator>=($t lhs, $t rhs)
          { return (lhs - rhs) >= difference_type(0); }
      };
    }
  }

  @*check-for-required-operators*@(ic, has_op);

  if (!has_op(meta::operators::op_plus_plus, @*op-params*@::post)) {
    if (ic == ^^input_iterator_tag) {
      tokens += ^^{
        constexpr void operator++(int) { ++*this; }
      };
    } else {
      tokens += ^^{
        constexpr $t operator++(int) {
          auto retval = *this;
          ++*this;
          return retval;
        }
      };
    }
  };

  if (is_bidirectional &&
      !has_op(meta::operators::op_minus_minus, @*op-params*@::post)) {
    tokens += ^^{
      constexpr $t operator--(int) {
        auto retval = *this;
        --*this;
        return retval;
      }
    };
  }

  return tokens;
}

consteval void @*detect-adapted-ops*@(                        // @*exposition only*@
  meta::info adapted, @*detect-decls*@& decls) {
  auto& aliases = decls.aliases_;
  auto adapted_t = type_of(adapted);
  if (!aliases.reference.alias) {
    bool const adapted_deref =
      extract<bool>(substitute(^^@*adapted-iter-can-deref*@, {adapted_t}));
    if (adapted_deref) {
      aliases.reference = {
        dealias(substitute(^^@*adapted-iter-deref-result*@, {adapted_t})),
        false
      };
    }
  }
  if (!aliases.difference_type.alias) {
    bool const adapted_subtract = extract<bool>(
      substitute(^^@*adapted-iter-can-subtract-unknown-result*@, {adapted_t}));
    if (adapted_subtract) {
      aliases.difference_type = {
        dealias(substitute(^^@*adapted-iter-subtract-result*@, {adapted_t})),
        false
      };
    }
  }
}

consteval bool @*valid-iter-concept*@(meta::info ic);  // @*exposition only*@

template<bool Proxy>
struct @*iterator-interface-t*@ {                             // @*exposition only*@
  consteval @*iterator-interface-t*@() = default;
  consteval @*iterator-interface-t*@(string_view adapted_name) :
    adapted_name_(adapted_name)
    {}
  consteval @*iterator-interface-t*@(u8string_view adapted_name) :
    u8_adapted_name_(adapted_name)
    {}

  consteval meta::token_sequence inject_members(meta::info t) const {
    @*detect-decls*@ decls(t, adapted_name_, u8_adapted_name_);
    auto const ic = decls.iterator_concept();
    auto const adapted = decls.adapted();
    if (!@*valid-iter-concept*@(ic)) {
      throw invalid_argument("Invalid or missing iterator_concept; must be "
                             "one of std::*_iterator_tag.");
    }
    if (adapted != meta::info())
      @*detect-adapted-ops*@(adapted, decls);

    auto const& aliases = decls.aliases();
    meta::info reference = *aliases.reference.alias;
    meta::info value_type =
      aliases.value_type.alias ? *aliases.value_type.alias : remove_reference(reference);
    meta::info pointer = aliases.pointer.alias ?
      *aliases.pointer.alias :
      (Proxy ? substitute(^^proxy_arrow_result, {reference}) : add_pointer(value_type));
    meta::info difference_type =
      aliases.difference_type.alias ? *aliases.difference_type.alias : ^^ptrdiff_t;
    return @*iterator-interface-impl*@(
      ic, reference, value_type, pointer, difference_type, t, adapted, decls);
  }

private:
  string_view adapted_name_ = {};
  u8string_view u8_adapted_name_ = {};
};

struct iterator_interface : @*iterator-interface-t*@<false>
{
  consteval iterator_interface() = default;
  consteval iterator_interface(string_view adapted_name) :
    @*iterator-interface-t*@<false>(adapted_name)
    {}
  consteval iterator_interface(u8string_view adapted_name) :
    @*iterator-interface-t*@<false>(adapted_name)
    {}
};

struct proxy_iterator_interface : @*iterator-interface-t*@<true>
{
  consteval proxy_iterator_interface() = default;
  consteval proxy_iterator_interface(string_view adapted_name) :
    @*iterator-interface-t*@<true>(adapted_name)
    {}
  consteval proxy_iterator_interface(u8string_view adapted_name) :
    @*iterator-interface-t*@<true>(adapted_name)
    {}
};
```

`inject_members` is recognized by the implementation, and is called when the
class associated with this metaclass is about to be closed.  `inject_members`
is part of the design in [@P4380R1]{.title}, and is intended as the callback
for injecting tokens into a class just before it is fully defined.  This is
where all the work of `iterator_interface` gets done.

`iterator_interface` and `proxy_iterator_interface` are each default
constructible.  This is the typical use case.  They are each constructible
from either a `string_view` or a `u8string_view`.  This is provided as a means
of naming the iterator data member of the associated class that is being
adapted, when the user wants to adapt an existing iterator, instead of writing
all the operations themself.

The vanilla and `u8` versions are provided because the reflection API has both
`identifier_of` and `u8identifier_of`.  For most user, most of the time,
`string_view` will suffice.  If they need to use `u8string_view`, howver, that
is also supported.

Let's look at the semantics of the entities in the listing above.

### `@*check-for-required-operators*@`

`@*check-for-required-operators*@` checks that the required operations are
defined, based on the given iterator concept.  If one is found missing, the
implementation should indicate this to the user in some implementation-defined
way, and the implementation should render the call to
`@*check-for-required-operators*@` non-constant.

### `@*valid-iter-concept*@`

`@*valid-iter-concept*@` returns `true` if the given reflection is the
reflection of one of the iterator tags, and `false` otherwise.

## Add a feature test macro

Add the feature test macro `__cpp_lib_iterator_interface`.

## Incompatibility of input iterators with non-`ranges` algorithms

Based on LEWG telecon and reflector feedback, I changed the way
`iterator_interface` works in the input iterator case.  In particular,
`operator++(int)` now returns `void`, and there is no `iterator_category`
nested type.

This breaks use of non-`ranges` algorithms.  Given input iterators `it` and
`end` of some type `I` made using `iterator_interface`, `std::copy(it, end,
/*...*/)` is ill-formed, though `std::ranges::copy(it, end, /*...*/)` works
fine.

The design presented here adheres very closely to the `std::input_iterator`
concept in the input iterator case.  That is, it tries not to provide any API
outside of that concept -- that's why `operator++(int)` returns `void` and why
it does not define `iterator_category`.

Note that users can restore pre-`ranges` compatibility if they want, by
providing a few operations and defining `iterator_category` in their derived
type.

## Design notes

Here is a handy table listing all the user-provided operations necessary to
implement all the various iterator concepts.  This is every user-defined
operation, even though no one iterator requires all of them.  A later table
will indicate which operations are needed when implementing which iterator
concept.  In the table, `Iter` is a user-defined type derived from
`iterator_interface`; `i` and `i2` are objects of type `Iter`; `reference` is
the type passed as the `Reference` template parameter to `iterator_interface`;
`pointer` is the type passed as the `Pointer` template parameter to
`iterator_interface`; and `n` is a value of type `difference_type`.

+------------+-------------------------------------+-------------------------------------------------------------------+---------------------------------------------------------------------------------------------+
| Expression | Return Type                         | Semantics                                                         | Notes                                                                                       |
+============+=====================================+===================================================================+=============================================================================================+
| `*i`       | Convertible to `reference`.         | Dereferences `i` and returns the result.                          | _Precondition:_ `i` is dereferenceable.                                                     |
+------------+-------------------------------------+-------------------------------------------------------------------+---------------------------------------------------------------------------------------------+
| `i == i2`  | Convertible to `bool`.              | Returns true if and only if `i` and `i2` refer to the same value. | _Precondition:_ `(i, i2)` is in the domain of `==`.                                         |
+------------+-------------------------------------+-------------------------------------------------------------------+---------------------------------------------------------------------------------------------+
| `i2 - i`   | Convertible to `difference_type`.   | Returns `n`.                                                      | _Precondition:_ there exists a value `n` of type `difference_type` such that `i + n == i2`. |
+------------+-------------------------------------+-------------------------------------------------------------------+---------------------------------------------------------------------------------------------+
| `++i`      | `Iter &`                            | Increments `i`.                                                   |                                                                                             |
+------------+-------------------------------------+-------------------------------------------------------------------+---------------------------------------------------------------------------------------------+
| `--i`      | `Iter &`                            | Decrements `i`.                                                   |                                                                                             |
+------------+-------------------------------------+-------------------------------------------------------------------+---------------------------------------------------------------------------------------------+
| `i += n`   | `Iter &`                            | `difference_type m = n;` \                                        |                                                                                             |
|            |                                     | `if (m >= 0)`            \                                        |                                                                                             |
|            |                                     | `&nbsp&nbsp&nbsp&nbsp`{=html}`while (m--) ++i;` \                 |                                                                                             |
|            |                                     | `else`                   \                                        |                                                                                             |
|            |                                     | `&nbsp&nbsp&nbsp&nbsp`{=html}`while (m++) --i;`                   |                                                                                             |
+------------+-------------------------------------+-------------------------------------------------------------------+---------------------------------------------------------------------------------------------+

This table shows which user-definable operations must be defined to meet the
requirements of each of the iterator concepts. `i`, `i2`, and `n` have the
same meaning here as they do in the previous table.

+-------------------------------------------------+---------------------------+
| Concept                                         | Operations                |
+=================================================+===========================+
| `input_iterator`                                | `*i` \                    |
|                                                 | `++i`                     |
+-------------------------------------------------+---------------------------+
| `output_iterator`                               | `*i` \                    |
|                                                 | `++i` \                   |
+-------------------------------------------------+---------------------------+
| `forward_iterator`                              | `*i` \                    |
|                                                 | `i == i2` \               |
|                                                 | `++i`                     |
+-------------------------------------------------+---------------------------+
| `bidirectional_iterator`                        | `*i` \                    |
|                                                 | `i == i2` \               |
|                                                 | `++i` \                   |
|                                                 | `--i`                     |
+-------------------------------------------------+---------------------------+
| `random_access_iterator`/`contiguous_iterator`  | `*i` \                    |
|                                                 | `i - i2` \                |
|                                                 | `i += n`                  |
+-------------------------------------------------+---------------------------+

### The name `iterator_interface`

Also during the 2023-01-17 Library Evolution telecon, someone suggested the
alternate name `iterator_facade`.  I have received no other recommendations
for alternate names.  LEWG may want to poll on which of these two names it
prefers.

# Performance

This library's goal is not to provide high performance, so much as it is to
provide convenience -- to make iterators easy to write.

However, this library is unlikely to have much impact on performance, since
`iterator_interface`'s operations are all short inline functions that simply
forward to a provided operation.  Optimizers are pretty good at optimizing
away function calls like that.

As with any performance claim, this should be verified via measurement.  Since
the provided operations come from outside `iterator_interface`, measuring any
one (or N) specializations of `iterator_interface` will not give the full
story of all possible performance scenarios.  So, I have not tried to
characterize the performance cost of using `iterator_interface` here.

Users that require maximum performance should of course measure the
performance of their code that uses `iterator_interface`, and, if it is found
wanting, reimplement their code without using `iterator_interface`.

# Wording

Add to `[iterator.synopsis]`, just before `[stream.iterators]`:

::: add

> ```c++
>  @*// [iterator.interface], iterator interface*@
>  @*// [iterator.interface.helpers], iterator interface helpers*@
>  template<typename T>
>    requires is_object_v<T>
>  class proxy_arrow_result;                                                                    // @*freestanding*@
>
>  @*// [iterator.interface], class* `iterator_interface`@
>  class iterator_interface;                                                                    // @*freestanding*@
>
>  @*// [iterator.interface.proxy], class* `proxy_iterator_interface`@
>  class proxy_iterator_interface;                                                              // @*freestanding*@
> ```

:::

Add to the end of `[predef.iterators]`:

::: add

X.X.X Iterator interface [iterator.interface]

X.X.X.1 General [iterator.interface.general]

[1]{.pnum} The classes `iterator_interface` and `proxy_iterator_interface` are
helpers for defining iterator types.

X.X.X.2 Helpers [iterator.interface.helpers]

[1]{.pnum} `proxy_arrow_result` is used as the `pointer` alias in classes
created with `proxy_iterator_interface`.

```c++
namespace std {
  template<typename T>
    requires is_object_v<T>
  class proxy_arrow_result {
    T value_;                                               // @*exposition only*@

  public:
    constexpr proxy_arrow_result(const T& value) noexcept(noexcept(T(value))) :
      value_(value)
    {}
    constexpr proxy_arrow_result(T&& value) noexcept(noexcept(T(std::move(value)))) :
      value_(std::move(value))
    {}

    constexpr const T* operator->() const noexcept { return &value_; }
    constexpr T* operator->() noexcept { return &value_; }
  };
```

X.X.X.3 Class `iterator_interface` [iterator.interface.class]

```c++
namespace std {
  struct @*iterator-alias*@ {                                   // @*exposition only*@
    std::optional<std::meta::info> alias;
    bool defined_by_user = false; // otherwise, deduced (only relevant when !!alias)

    constexpr bool operator==(@*iterator-alias*@ const &) const noexcept = default;
  };

  struct @*iterator-aliases*@ {                                 // @*exposition only*@
    @*iterator-alias*@ reference;
    @*iterator-alias*@ value_type;
    @*iterator-alias*@ pointer;
    @*iterator-alias*@ difference_type;
  };

  enum struct @*op-params*@ : unsigned int {                    // @*exposition only*@
    not_found = 0,   // type T does not contain this operator
    t = 1 << 0,      // unary; takes a T
    pre = t,         // pre-increment or pre-decrement
    t_t = 1 << 1,    // binary; takes two Ts
    n_t = 1 << 2,    // binary; takes a signed integral type and a T
    t_n = 1 << 3,    // binary; takes a T and a signed integral type
    post = 1 << 4,   // post-increment or post-decrement
    other = 1 << 5,  // takes some set of parameters not covered above
    any = 0xffffffff
  };

  enum struct @*member*@ { yes, no };                           // @*exposition only*@

  consteval @*op-params*@ @*params-of*@(                            // @*exposition only*@
    meta::info t, meta::operators op, meta::info f, @*member*@ m) {
    auto params = parameters_of(f);
    if (params.empty() && m == @*member*@::yes) {
      return @*op-params*@::t;
    } else if (params.size() == 1u) {
      auto const first_param_type = remove_cvref(type_of(params[0]));
      bool const first_param_is_t = first_param_type == t;
      if (first_param_is_t)
        return m == @*member*@::yes ? @*op-params*@::t_t : @*op-params*@::t;
      if (type_of(params[0]) == ^^int) {
        if (op == meta::operators::op_plus_plus || op == meta::operators::op_minus_minus) {
          return @*op-params*@::post;
        }
      }
      if (is_integral_type(first_param_type) && is_signed_type(first_param_type))
        return @*op-params*@::t_n;
    } else if (params.size() == 2u) {
      auto const first_param_type = remove_cvref(type_of(params[0]));
      bool const first_param_is_t = first_param_type == t;
      auto const second_param_type = remove_cvref(type_of(params[1]));
      bool const second_param_is_t = second_param_type == t;
      if (first_param_is_t) {
        if (second_param_is_t)
          return @*op-params*@::t_t;
        if ((type_of(params[1]) == ^^int) &&
            (op == meta::operators::op_plus_plus || op == meta::operators::op_minus_minus)) {
          return @*op-params*@::post;
        }
        if (is_integral_type(second_param_type) && is_signed_type(second_param_type))
          return @*op-params*@::t_n;
      } if (second_param_is_t) {
        if (is_integral_type(first_param_type) && is_signed_type(first_param_type))
          return @*op-params*@::n_t;
      }
    }
    return @*op-params*@::other;
  }

  struct @*detect-decls*@ {                                     // @*exposition only*@
    consteval @*detect-decls*@(
      meta::info t, string_view adapted_name, u8string_view u8_adapted_name) :
      ops_{} {
      if (!adapted_name.empty() || !u8_adapted_name.empty()) {
        for (meta::info m:
               meta::nonstatic_data_members_of(t, meta::access_context::unchecked())) {
          if (adapted_name == identifier_of(m) || u8_adapted_name == u8identifier_of(m)) {
            adapted_ = m;
            break;
          }
        }
        if (adapted_ == meta::info()) {
          string msg = "could not find data member '";
          auto const prev_size = msg.size();
          msg.resize(prev_size + adapted_name.size() + u8_adapted_name.size());
          auto it = ranges::copy(adapted_name, msg.data() + prev_size).out;
          ranges::copy(u8_adapted_name, it);
          msg += "' to adapt";
          throw invalid_argument(msg);
        }
      }
      vector members = members_of(t, meta::access_context::unchecked());
      auto const non_aliases =
          ranges::stable_partition(members, meta::is_type_alias);
      auto const aliases = ranges::subrange(members.begin(), non_aliases.begin());
      for (meta::info f : aliases) {
        auto const id = identifier_of(f);
        if (id == "iterator_concept") {
          ic_ = dealias(f);
        } else if (id == "reference") {
          aliases_.reference = {dealias(f), true};
        } else if (id == "value_type") {
          aliases_.value_type = {dealias(f), true};
        } else if (id == "pointer") {
          aliases_.pointer = {dealias(f), true};
        } else if (id == "difference_type") {
          aliases_.difference_type = {dealias(f), true};
        }
      }
      auto const record_operator =
        [this](meta::operators op, @*op-params*@ params = @*op-params*@::other) {
          ops_[
            static_cast<int>(op) - static_cast<int>(meta::operators::op_new)
          ] |= (unsigned int)params;
        };
      for (meta::info f : non_aliases) {
        if (!is_operator_function(f) || is_special_member_function(f))
          continue;
        auto const op = operator_of(f);
        if (op == meta::operators::op_star) {
          auto params = parameters_of(f);
          if (!params.empty())
            continue;
          record_operator(op, @*params-of*@(t, op, f, @*member*@::yes));
          if (!aliases_.reference.alias)
            aliases_.reference = {return_type_of(f), false};
        } else if (op == meta::operators::op_plus || op == meta::operators::op_minus) {
          auto params = parameters_of(f);
          if (params.size() != 1u)
            continue;
          record_operator(op, @*params-of*@(t, op, f, @*member*@::yes));
          if (op == meta::operators::op_minus &&
              remove_cvref(type_of(params[0])) == t &&
              !aliases_.difference_type.alias) {
            aliases_.difference_type = {return_type_of(f), false};
          }
        } else {
          record_operator(op, @*params-of*@(t, op, f, @*member*@::yes));
        }
      }
      for (meta::info f : hidden_friends_of(t)) {
        if (!is_operator_function(f))
          continue;
        auto const op = operator_of(f);
        if (op == meta::operators::op_star) {
          auto params = parameters_of(f);
          if (params.size() != 1u || remove_cvref(type_of(params[0])) != t)
            continue;
          record_operator(op, @*params-of*@(t, op, f, @*member*@::no));
          if (!aliases_.reference.alias)
            aliases_.reference = {return_type_of(f), false};
        } else if (op == meta::operators::op_plus || op == meta::operators::op_minus) {
          auto params = parameters_of(f);
          if (params.size() != 2u)
            continue;
          record_operator(op, @*params-of*@(t, op, f, @*member*@::no));
          if (op == meta::operators::op_minus &&
              remove_cvref(type_of(params[0])) == t &&
              remove_cvref(type_of(params[1])) == t &&
              !aliases_.difference_type.alias) {
            aliases_.difference_type = {return_type_of(f), false};
          }
        } else if (op == meta::operators::op_plus_plus || op == meta::operators::op_minus_minus) {
          auto params = parameters_of(f);
          if (params.empty() || remove_cvref(type_of(params[0])) != t)
            continue;
          record_operator(op, @*params-of*@(t, op, f, @*member*@::no));
        } else {
          record_operator(op, @*params-of*@(t, op, f, @*member*@::no));
        }
      }
    }

    consteval bool operator()(meta::operators op,
                              @*op-params*@ params = @*op-params*@::any) const {
      return ops_[static_cast<int>(op) -
                  static_cast<int>(meta::operators::op_new)] &
        (unsigned int)params;
    }

    constexpr @*iterator-alias*@ const& aliases() const { return aliases_; }
    constexpr meta::info iterator_concept() const { return ic_; }
    constexpr meta::info adapted() const { return adapted_; }

    consteval void gained_op(meta::operators op,
                             @*op-params*@ params = @*op-params*@::other) {
      ops_[static_cast<int>(op) -
           static_cast<int>(meta::operators::op_new)] |=
        (unsigned int)params;
    }

  private:
    static_assert(static_cast<int>(meta::operators::op_new) <
          static_cast<int>(meta::operators::op_comma));
    static_assert(static_cast<int>(meta::operators::op_comma) -
          static_cast<int>(meta::operators::op_new) + 1 == 44);

    array<unsigned char, 44> ops_;
    @*iterator-alias*@ aliases_;
    meta::info ic_ = {};
    meta::info adapted_ = {};

    friend consteval void @*detect-adapted-ops*@(meta::info, @*detect-decls*@&);
  };

  template <typename T>
  constexpr bool @*adapted-iter-can-deref*@ =                   // @*exposition only*@
    requires(T const& x) { *x; };
  template <typename T>
  constexpr bool @*adapted-iter-can-eq*@ =                      // @*exposition only*@
    requires(T const& x, T const& y) { { x == y } -> std::convertible_to<bool>; };
  template <typename T>
  constexpr bool @*adapted-iter-can-pre-incr*@ =                // @*exposition only*@
    requires(T& x) { ++x; };
  template <typename T>
  constexpr bool @*adapted-iter-can-pre-decr*@ =                // @*exposition only*@
    requires(T& x) { --x; };
  template <typename T, typename DifferenceT>
  constexpr bool @*adapted-iter-can-plus-eq*@ =                 // @*exposition only*@
    requires(T& x, DifferenceT n) { x += n; };
  template<typename T, typename DifferenceT>
  constexpr bool @*adapted-iter-can-subtract*@ =                // @*exposition only*@
    requires (T const& x, T const& y) {
      {x - y} -> std::convertible_to<DifferenceT>;
    };
  template<typename T>
  constexpr bool @*adapted-iter-can-subtract-unknown-result*@ = // @*exposition only*@
    requires (T const& x, T const& y) {
      {x - y};
    };
  template<typename T>
  constexpr bool @*adapted-iter-can-equals*@ =                  // @*exposition only*@
    requires (T const& x, T const& y) {
      {x == y} -> std::convertible_to<bool>;
    };
  template<typename T>
  constexpr bool @*adapted-iter-can-spaceship*@ =               // @*exposition only*@
    requires (T const& x, T const& y) {
      {x <=> y};
    };

  template <typename T>
  using @*adapted-iter-deref-result*@ =                         // @*exposition only*@
    decltype(*std::declval<T const&>());
  template <typename T>
  using @*adapted-iter-subtract-result*@ =                      // @*exposition only*@
    decltype(std::declval<T const&>() - std::declval<T const&>());

  consteval void @*check-for-required-operators*@(              // @*exposition only*@
    meta::info ic, @*detect-decls*@ const& decls);

  consteval meta::token_sequence @*iterator-interface-impl*@(   // @*exposition only*@
    meta::info ic, meta::info ref, meta::info vt,
    meta::info ptr, meta::info dt, meta::info t,
    meta::info adapted, @*detect-decls*@& has_op) {
    auto const& aliases = has_op.aliases();

    // nested types
    if (ic == ^^output_iterator_tag)
      ptr = ^^void;

    auto tokens = ^^{ public: };

    if (!aliases.reference.alias || !aliases.reference.defined_by_user)
      tokens += ^^{ using reference = $ref; };

    if (!aliases.value_type.alias || !aliases.value_type.defined_by_user)
      tokens += ^^{ using value_type = remove_const_t<$vt>; };

    if (!aliases.pointer.alias || !aliases.pointer.defined_by_user)
      tokens += ^^{ using pointer = $ptr; };

    if (!aliases.difference_type.alias || !aliases.difference_type.defined_by_user)
      tokens += ^^{ using difference_type = $dt; };

    if (is_base_of_type(^^forward_iterator_tag, ic)) {
      meta::info iter_cat;
      if (!is_reference_type(ref)) {
        iter_cat = ^^input_iterator_tag;
      } else if (is_base_of_type(^^random_access_iterator_tag, ic)) {
        iter_cat = ^^random_access_iterator_tag;
        } else if (is_base_of_type(^^bidirectional_iterator_tag, ic)) {
        iter_cat = ^^bidirectional_iterator_tag;
      } else {
        iter_cat = ^^forward_iterator_tag;
      }
      tokens += ^^{ using iterator_category = \(iter_cat); };
    }

    // operators
    bool const is_random_access = is_base_of_type(^^random_access_iterator_tag, ic);
    bool const is_bidirectional = is_base_of_type(^^bidirectional_iterator_tag, ic);

    // operators from adapted iterator
    bool const is_adapting = adapted != meta::info();
    if (is_adapting) {
      auto adapted_t = type_of(adapted);
      bool const adapted_deref =
        extract<bool>(substitute(^^@*adapted-iter-can-deref*@, {adapted_t}));
      bool const adapted_equals =
        extract<bool>(substitute(^^@*adapted-iter-can-equals*@, {adapted_t}));
      bool const adapted_spaceship =
        extract<bool>(substitute(^^@*adapted-iter-can-spaceship*@, {adapted_t}));
      bool const adapted_plus_eq =
        extract<bool>(substitute(^^@*adapted-iter-can-plus-eq*@, {adapted_t, dt}));
      bool const adapted_pre_incr =
        extract<bool>(substitute(^^@*adapted-iter-can-pre-incr*@, {adapted_t}));
      bool const adapted_pre_decr =
        extract<bool>(substitute(^^@*adapted-iter-can-pre-decr*@, {adapted_t}));
      bool const adapted_subtract =
        extract<bool>(substitute(^^@*adapted-iter-can-subtract*@, {adapted_t, dt}));

      if (adapted_deref && !has_op(meta::operators::op_star)) {
        tokens += ^^{
          constexpr decltype(auto) operator*(this auto&& self) {
            return *self.base_reference();
          }
        };
        has_op.gained_op(meta::operators::op_star);
      }
      if (adapted_plus_eq && is_random_access &&
          !has_op(meta::operators::op_plus_equals, @*op-params*@::t_n)) {
        tokens += ^^{
          constexpr $t& operator+=(difference_type n) {
            base_reference() += n;
            return *this;
          }
        };
        has_op.gained_op(meta::operators::op_plus_equals, @*op-params*@::t_n);
      }
      if (adapted_pre_incr && !is_random_access &&
          !has_op(meta::operators::op_plus_plus, @*op-params*@::pre)) {
        tokens += ^^{
          constexpr $t& operator++() {
            ++base_reference();
            return *this;
          }
        };
        has_op.gained_op(meta::operators::op_plus_plus, @*op-params*@::pre);
      }
      if (adapted_pre_decr && !is_random_access && is_bidirectional &&
          !has_op(meta::operators::op_minus_minus, @*op-params*@::pre)) {
        tokens += ^^{
          constexpr $t& operator--() {
            --base_reference();
            return *this;
          }
        };
        has_op.gained_op(meta::operators::op_minus_minus, @*op-params*@::pre);
      }
      if (adapted_subtract && is_random_access &&
          !has_op(meta::operators::op_minus, @*op-params*@::t_t)) {
        tokens += ^^{
          friend constexpr difference_type operator-($t lhs, $t rhs) {
            return static_cast<$dt>(lhs.base_reference() - rhs.base_reference());
          }
        };
        has_op.gained_op(meta::operators::op_minus, @*op-params*@::t_t);
      }
      if (adapted_equals && (ic != ^^output_iterator_tag) &&
          !has_op(meta::operators::op_equals_equals, @*op-params*@::t_t)) {
        tokens += ^^{
          friend constexpr bool operator==($t const& lhs, $t const& rhs) {
            return static_cast<bool>(lhs.base_reference() == rhs.base_reference());
          }
        };
        has_op.gained_op(meta::operators::op_equals_equals, @*op-params*@::t_t);
      }
      if (adapted_spaceship && is_random_access &&
          !has_op(meta::operators::op_spaceship, @*op-params*@::t_t)) {
        tokens += ^^{
          friend constexpr auto operator<=>($t const& lhs, $t const& rhs) {
            return lhs.base_reference() <=> rhs.base_reference();
          }
        };
        has_op.gained_op(meta::operators::op_spaceship, @*op-params*@::t_t);
      }
    }

    if ((ptr != ^^void) && is_reference_type(ref) &&
        !has_op(meta::operators::op_arrow)) {
      tokens += ^^{
        constexpr auto operator->(this auto&& self) {
          return boost::stl_interfaces::detail::make_pointer<pointer, reference>(*self);
        }
      };
    }

    if (has_op(meta::operators::op_plus_equals)) {
      if (!has_op(meta::operators::op_square_brackets, @*op-params*@::t_n)) {
        tokens += ^^{
          constexpr reference operator[](difference_type n) const {
            auto retval = *this;
            retval += n;
            return *retval;
          }
        };
      }
      if (!has_op(meta::operators::op_plus_plus, @*op-params*@::pre)) {
        tokens += ^^{
          constexpr $t& operator++() {
            return *this += difference_type(1);
          }
        };
        has_op.gained_op(meta::operators::op_plus_plus, @*op-params*@::pre);
      }
      if (!has_op(meta::operators::op_minus_minus, @*op-params*@::pre)) {
        tokens += ^^{
          constexpr $t& operator--() {
            return *this += -difference_type(1);
          }
        };
      }
      if (!has_op(meta::operators::op_minus_equals, @*op-params*@::t_n)) {
        tokens += ^^{
          constexpr $t& operator-=(difference_type n) {
            return *this += -n;
          }
        };
        has_op.gained_op(meta::operators::op_minus_minus, @*op-params*@::t_n);
      }
      if (!has_op(meta::operators::op_plus, @*op-params*@::t_n)) {
        tokens += ^^{
          friend constexpr $t operator+($t it, $t::difference_type n)
            { return it += n; }
        };
      }
      if (!has_op(meta::operators::op_plus, @*op-params*@::n_t)) {
        tokens += ^^{
          friend constexpr $t operator+($t::difference_type n, $t it)
            { return it += n; }
        };
      }
      if (!has_op(meta::operators::op_minus, @*op-params*@::t_n)) {
        tokens += ^^{
          friend constexpr $t operator-($t it, $t::difference_type n)
            { return it += -n; }
        };
      }
      if (has_op(meta::operators::op_minus) &&
          !has_op(meta::operators::op_spaceship, @*op-params*@::t_t)) {
        tokens += ^^{
          friend constexpr auto operator<=>($t lhs, $t rhs) {
            difference_type const diff = lhs - rhs;
            return diff < difference_type(0) ? strong_ordering::less :
              difference_type(0) < diff ? strong_ordering::greater :
              strong_ordering::equal;
            }
        };
      }
      if (!has_op(meta::operators::op_equals_equals, @*op-params*@::t_t)) {
        tokens += ^^{
          friend constexpr bool operator==($t lhs, $t rhs)
            { return (lhs - rhs) == 0; }
        };
      }
      if (has_op(meta::operators::op_equals_equals) &&
          !has_op(meta::operators::op_exclamation_equals, @*op-params*@::t_t)) {
        tokens += ^^{
          friend constexpr bool operator!=($t lhs, $t rhs)
            { return !(lhs == rhs); }
        };
      }
      if (has_op(meta::operators::op_minus) &&
          !has_op(meta::operators::op_less, @*op-params*@::t_t)) {
        tokens += ^^{
          friend constexpr bool operator<($t lhs, $t rhs)
            { return (lhs - rhs) < difference_type(0); }
        };
      }
      if (has_op(meta::operators::op_minus) &&
          !has_op(meta::operators::op_less_equals, @*op-params*@::t_t)) {
        tokens += ^^{
          friend constexpr bool operator<=($t lhs, $t rhs)
            { return (lhs - rhs) <= difference_type(0); }
        };
      }
      if (has_op(meta::operators::op_minus) &&
          !has_op(meta::operators::op_greater, @*op-params*@::t_t)) {
        tokens += ^^{
          friend constexpr bool operator>($t lhs, $t rhs)
            { return (lhs - rhs) > difference_type(0); }
        };
      }
      if (has_op(meta::operators::op_minus) &&
          !has_op(meta::operators::op_greater_equals, @*op-params*@::t_t)) {
        tokens += ^^{
          friend constexpr bool operator>=($t lhs, $t rhs)
            { return (lhs - rhs) >= difference_type(0); }
        };
      }
    }

    @*check-for-required-operators*@(ic, has_op);

    if (!has_op(meta::operators::op_plus_plus, @*op-params*@::post)) {
      if (ic == ^^input_iterator_tag) {
        tokens += ^^{
          constexpr void operator++(int) { ++*this; }
        };
      } else {
        tokens += ^^{
          constexpr $t operator++(int) {
            auto retval = *this;
            ++*this;
            return retval;
          }
        };
      }
    };

    if (is_bidirectional &&
        !has_op(meta::operators::op_minus_minus, @*op-params*@::post)) {
      tokens += ^^{
        constexpr $t operator--(int) {
          auto retval = *this;
          --*this;
          return retval;
        }
      };
    }

    return tokens;
  }

  consteval void @*detect-adapted-ops*@(                        // @*exposition only*@
    meta::info adapted, @*detect-decls*@& decls) {
    auto& aliases = decls.aliases_;
    auto adapted_t = type_of(adapted);
    if (!aliases.reference.alias) {
      bool const adapted_deref =
        extract<bool>(substitute(^^@*adapted-iter-can-deref*@, {adapted_t}));
      if (adapted_deref) {
        aliases.reference = {
          dealias(substitute(^^@*adapted-iter-deref-result*@, {adapted_t})),
          false
        };
      }
    }
    if (!aliases.difference_type.alias) {
      bool const adapted_subtract = extract<bool>(
        substitute(^^@*adapted-iter-can-subtract-unknown-result*@, {adapted_t}));
      if (adapted_subtract) {
        aliases.difference_type = {
          dealias(substitute(^^@*adapted-iter-subtract-result*@, {adapted_t})),
          false
        };
      }
    }
  }

  consteval bool @*valid-iter-concept*@(meta::info ic);  // @*exposition only*@

  template<bool Proxy>
  struct @*iterator-interface-t*@ {                             // @*exposition only*@
    consteval @*iterator-interface-t*@() = default;
    consteval @*iterator-interface-t*@(string_view adapted_name) :
      adapted_name_(adapted_name)
        {}
    consteval @*iterator-interface-t*@(u8string_view adapted_name) :
      u8_adapted_name_(adapted_name)
        {}

    consteval meta::token_sequence inject_members(meta::info t) const {
      @*detect-decls*@ decls(t, adapted_name_, u8_adapted_name_);
      auto const ic = decls.iterator_concept();
      auto const adapted = decls.adapted();
      if (!@*valid-iter-concept*@(ic)) {
        throw invalid_argument("Invalid or missing iterator_concept; must be "
                               "one of std::*_iterator_tag.");
      }
      if (adapted != meta::info())
        @*detect-adapted-ops*@(adapted, decls);

      auto const& aliases = decls.aliases();
      meta::info reference = *aliases.reference.alias;
      meta::info value_type =
        aliases.value_type.alias ? *aliases.value_type.alias : remove_reference(reference);
      meta::info pointer = aliases.pointer.alias ?
        *aliases.pointer.alias :
        (Proxy ? substitute(^^proxy_arrow_result, {reference}) : add_pointer(value_type));
      meta::info difference_type =
        aliases.difference_type.alias ? *aliases.difference_type.alias : ^^ptrdiff_t;
      return @*iterator-interface-impl*@(
        ic, reference, value_type, pointer, difference_type, t, adapted, decls);
    }

  private:
    string_view adapted_name_ = {};
    u8string_view u8_adapted_name_ = {};
  };

  struct iterator_interface : @*iterator-interface-t*@<false>
  {
    consteval iterator_interface() = default;
    consteval iterator_interface(string_view adapted_name) :
      @*iterator-interface-t*@<false>(adapted_name)
        {}
    consteval iterator_interface(u8string_view adapted_name) :
      @*iterator-interface-t*@<false>(adapted_name)
        {}
  };
}
```

[1]{.pnum} The exposition-only function `@*check-for-required-operators*@`
checks that the user has implemented all the required operations associated
with an iterator's iterator concept.

`consteval void @*check-for-required-operators*@(meta::info ic, @*detect-decls*@ const& decls);`

[2]{.pnum} *Effects*: Given the reflection of the iterator concept `ic`,
checks that all of the required operations associated with `ic` have been
detected, based on the state of `decls`.  If any operation is found not to be
detected, an exception is thrown.  Implementations are encouraged to provide a
message in the thrown exception that includes the iterator concept that is in
use, and which specific operation was undetected.

[3]{.pnum} *Throws*: `invalid_argument` if a required operation has not been
detected.

[4]{.pnum} The exposition-only function `@*valid-iter-concept*@` checks for
the validity of the given reflection of an iterator's iterator concept type.

`consteval bool @*valid-iter-concept*@(meta::info ic);`

[5]{.pnum} *Returns*: `true` iff `ic` is a reflection of one of
`input_iterator_tag`, `output_iterator_tag`, `forward_iterator_tag`,
`bidirectional_iterator_tag`, `random_access_iterator_tag`, or
`contiguous_iterator_tag`.

X.X.X.4 Class `proxy_iterator_interface` [iterator.interface.proxy]

```c++
struct proxy_iterator_interface : @*iterator-interface-t*@<true>
{
  consteval proxy_iterator_interface() = default;
  consteval proxy_iterator_interface(string_view adapted_name) :
    @*iterator-interface-t*@<true>(adapted_name)
      {}
  consteval proxy_iterator_interface(u8string_view adapted_name) :
    @*iterator-interface-t*@<true>(adapted_name)
      {}
};
```
:::

Add a new feature-test macro `__cpp_lib_iterator_interface`, with value
xxxxxx. This macro should also be defined in `<iterator>`.
