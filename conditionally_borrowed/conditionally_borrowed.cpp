// g++-13 -std=c++23 conditionally_borrowed.cpp -o borrowed

#include "conditionally_borrowed.hpp"

#include <array>
#include <iostream>
#include <sstream>
#include <vector>


int main()
{
    std::vector<int> vec = {1, 2, 3, 4, 5, 6};
    std::vector<int> vec2 = {2, 3, 4, 5, 6, 1};

    {
        std::cout << "=== transform ===\n\n";

        auto negate = [](auto x) { return -x; };

        auto old_view = vec | std::views::transform(negate);
        std::cout << "borrowed<old_view> = " << std::ranges::borrowed_range<decltype(old_view)> << "\n";
        std::cout << "sizeof(old_view.begin()) = " << sizeof(old_view.begin()) << "\n";
        static_assert(!std::ranges::borrowed_range<decltype(old_view)>);
        for (auto x : old_view) {
            std::cout << x << "\n";
        }
        std::cout << "\n";

        auto new_view = vec | std::ranges::z::views::transform(negate);
        std::cout << "borrowed<new_view> = " << std::ranges::borrowed_range<decltype(new_view)> << "\n";
        std::cout << "sizeof(new_view.begin()) = " << sizeof(new_view.begin()) << "\n";
        static_assert(std::ranges::borrowed_range<decltype(new_view)>);
        auto new_it = new_view.begin();
        new_it += 1;
        for (auto x : new_view) {
            std::cout << x << "\n";
        }
        std::cout << "\n";
    }

    return 0;
}

struct F
{
    constexpr int operator()(int i) { return i + 1; }
    // constexpr int operator()(int i) const { return i + 10; }
} inline constexpr f;

template<class R>
inline constexpr auto sum(R && r) -> int
{
    int s = 0;
    for (int i : r) {
        s += i;
    }
    return s;
}

void use()
{
    std::vector<int> v = {1, 2, 3};

    std::cout << sum(v | std::views::transform(f)) << '\n';
    std::cout << sum(v | std::ranges::z::views::transform(f)) << '\n';
}
