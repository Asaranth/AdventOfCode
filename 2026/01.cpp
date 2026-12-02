#include "Utils.h"

#include <algorithm>
#include <iostream>
#include <sstream>
#include <string>
#include <unordered_map>
#include <vector>

/**
 * Parses the puzzle input into IDs.
 * @param input Raw input containing whitespace-separated numbers.
 * @return The IDs in their original order.
 */
static std::vector<long long> parseInput(const std::string &input) {
    std::vector<long long> ids;
    std::istringstream lines(input);
    long long id;
    while (lines >> id) ids.push_back(id);
    return ids;
}

/**
 * Multiplies the three most frequent distinct IDs, preferring smaller IDs on ties.
 * @param ids Parsed puzzle IDs, containing at least three distinct values.
 * @return The product of the selected IDs.
 */
static long long solvePartOne(const std::vector<long long> &ids) {
    std::unordered_map<long long, std::size_t> counts;
    for (const auto id: ids) ++counts[id];

    std::vector<std::pair<long long, std::size_t> > ranked(counts.begin(), counts.end());
    std::ranges::sort(ranked, [](const auto &a, const auto &b) {
        return a.second != b.second ? a.second > b.second : a.first < b.first;
    });
    return ranked[0].first * ranked[1].first * ranked[2].first;
}

/**
 * Multiplies the three least frequent distinct IDs, preferring smaller IDs on ties.
 * @param ids Parsed puzzle IDs, containing at least three distinct values.
 * @return The product of the selected IDs.
 */
static long long solvePartTwo(const std::vector<long long> &ids) {
    std::unordered_map<long long, std::size_t> counts;
    for (const auto id: ids) ++counts[id];

    std::vector<std::pair<long long, std::size_t> > ranked(counts.begin(), counts.end());
    std::ranges::sort(ranked, [](const auto &a, const auto &b) {
        return a.second != b.second ? a.second < b.second : a.first < b.first;
    });
    return ranked[0].first * ranked[1].first * ranked[2].first;
}

int main() {
    const auto input = getInputData(1);
    const auto ids = parseInput(input);

    std::cout << "Part One: " << solvePartOne(ids) << '\n';
    std::cout << "Part Two: " << solvePartTwo(ids) << '\n';
}
