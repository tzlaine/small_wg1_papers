#include "conditionally_borrowed.hpp"

#include <benchmark/benchmark.h>

#include <algorithm>
#include <string>


template<typename F>
struct fat_callable
{
    template<typename... Args>
    auto operator()(Args &&... args) const
    {
        return f((Args &&) args...);
    }
    F f;
    std::array<int, 256> extra_bytes;
};

auto make_int_vec(int n)
{
    std::vector<int> retval(n);
    std::ranges::generate(retval, std::rand);
    return retval;
}

auto plus = [](auto x, auto y) { return x + y; };

int plus_ptr(int x, int y) { return x + y; }

auto lt = [](auto x, auto y) { return x < y; };

bool lt_ptr(int x, int y) { return x < y; }

auto identity = [](auto x) { return x; };

auto even = [](auto x) { return x % 2 == 0; };

bool even_ptr(int x) { return x % 2 == 0; }

auto negate = [](auto x) { return -x; };

void BM_transform_old(benchmark::State & state)
{
    auto const vec = make_int_vec(state.range(0));
    auto out = std::vector<int>(state.range(0));
    auto view = vec | std::views::transform(negate);
    while (state.KeepRunning()) {
        benchmark::DoNotOptimize(std::ranges::copy(view, out.begin()));
    }
}
void BM_transform_new(benchmark::State & state)
{
    auto const vec = make_int_vec(state.range(0));
    auto out = std::vector<int>(state.range(0));
    auto view = vec | std::ranges::z::views::transform(negate);
    while (state.KeepRunning()) {
        benchmark::DoNotOptimize(std::ranges::copy(view, out.begin()));
    }
}

int negate_ptr(int x) { return -x; }

void BM_ptr_transform_old(benchmark::State & state)
{
    auto const vec = make_int_vec(state.range(0));
    auto out = std::vector<int>(state.range(0));
    auto view = vec | std::views::transform(&negate_ptr);
    while (state.KeepRunning()) {
        benchmark::DoNotOptimize(std::ranges::copy(view, out.begin()));
    }
}
void BM_ptr_transform_new(benchmark::State & state)
{
    auto const vec = make_int_vec(state.range(0));
    auto out = std::vector<int>(state.range(0));
    auto view = vec | std::ranges::z::views::transform(&negate_ptr);
    while (state.KeepRunning()) {
        benchmark::DoNotOptimize(std::ranges::copy(view, out.begin()));
    }
}

#define POWER_10_ARGS                                                          \
    ->Arg(10)->Arg(100)->Arg(1000)->Arg(10000)->Arg(100000)->Arg(1000000)

BENCHMARK(BM_transform_old) POWER_10_ARGS;
BENCHMARK(BM_transform_new) POWER_10_ARGS;

BENCHMARK(BM_ptr_transform_old) POWER_10_ARGS;
BENCHMARK(BM_ptr_transform_new) POWER_10_ARGS;

BENCHMARK_MAIN()
