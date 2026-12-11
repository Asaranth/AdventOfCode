#include "Utils.h"

#include <algorithm>
#include <iostream>
#include <limits>
#include <optional>
#include <ranges>
#include <sstream>
#include <string>
#include <utility>
#include <vector>

struct Condition {
    char comparison;
    long long value;
};

struct Instruction {
    bool accumulatorFirst;
    char operation;
    long long value;
    std::optional<Condition> condition;
};

/**
 * Parses arithmetic instructions and their optional accumulator conditions.
 * @param input Raw puzzle input, with one instruction per line.
 * @return Instructions in their original order.
 */
static std::vector<Instruction> parseInstructions(const std::string &input) {
    std::vector<Instruction> instructions;
    std::istringstream inputStream(input);
    std::string line;

    while (std::getline(inputStream, line)) {
        std::istringstream lineStream(line);
        std::string accumulator, equals, left, right;
        Instruction instruction{};
        if (!(lineStream >> accumulator >> equals >> left >> instruction.operation >> right)) continue;

        instruction.accumulatorFirst = left == "acc";
        instruction.value = std::stoll(instruction.accumulatorFirst ? right : left);

        std::string ifKeyword, conditionAccumulator;
        Condition condition{};
        if (lineStream >> ifKeyword >> conditionAccumulator >> condition.comparison >> condition.value)
            instruction.condition = condition;

        instructions.push_back(instruction);
    }

    return instructions;
}

/**
 * Executes the instructions in order, applying operations whose conditions match.
 * @param instructions The parsed instructions.
 * @param value The initial accumulator value.
 * @return The final accumulator value.
 */
static long long solvePartOne(const std::vector<Instruction> &instructions, long long value) {
    long long acc = value;

    for (const auto &instruction : instructions) {
        if (instruction.condition) {
            const auto &condition = *instruction.condition;
            const bool matches = condition.comparison == '<' ? acc < condition.value : acc > condition.value;

            if (!matches) continue;
        }

        if (instruction.operation == '+') {
            acc += instruction.value;
        } else {
            acc = instruction.accumulatorFirst ? acc - instruction.value : instruction.value - acc;
        }
    }

    return acc;
}

/**
 * Counts the initial accumulator values that produce the target value.
 * Reverses each instruction using merged inclusive ranges of possible values,
 * keeping valid applied and skipped predecessors without enumerating each value.
 * @param instructions The parsed instructions.
 * @param target The desired final accumulator value.
 * @return The number of distinct initial values.
 */
static long long solvePartTwo(const std::vector<Instruction> &instructions, long long target) {
    using Range = std::pair<long long, long long>;
    std::vector<Range> possible{{target, target}};

    for (const auto & instruction : std::views::reverse(instructions)) {
        std::vector<Range> previous;

        for (const auto &[low, high] : possible) {
            Range applied;
            if (instruction.operation == '+') {
                applied = {low - instruction.value, high - instruction.value};
            } else if (instruction.accumulatorFirst) {
                applied = {low + instruction.value, high + instruction.value};
            } else {
                applied = {instruction.value - high, instruction.value - low};
            }

            if (!instruction.condition) {
                previous.push_back(applied);
                continue;
            }

            const auto &condition = *instruction.condition;
            if (condition.comparison == '<') {
                if (applied.first < condition.value) {
                    if (applied.second >= condition.value) applied.second = condition.value - 1;
                    previous.push_back(applied);
                }
                if (high >= condition.value) previous.emplace_back(std::max(low, condition.value), high);
            } else {
                if (applied.second > condition.value) {
                    if (applied.first <= condition.value) applied.first = condition.value + 1;
                    previous.push_back(applied);
                }
                if (low <= condition.value) previous.emplace_back(low, std::min(high, condition.value));
            }
        }

        std::ranges::sort(previous);
        possible.clear();
        for (const auto &[low, high] : previous) {
            if (!possible.empty() && (low <= possible.back().second ||
                (possible.back().second != std::numeric_limits<long long>::max() &&
                 low == possible.back().second + 1))) {
                possible.back().second = std::max(possible.back().second, high);
            } else {
                possible.emplace_back(low, high);
            }
        }
    }

    long long count = 0;
    for (const auto &[low, high] : possible) count += high - low + 1;
    return count;
}

int main() {
    const auto input = getInputData(11);
    const auto instructions = parseInstructions(input);

    std::cout << "Part One: " << solvePartOne(instructions, 2026) << '\n';
    std::cout << "Part Two: " << solvePartTwo(instructions, 2026) << '\n';
}