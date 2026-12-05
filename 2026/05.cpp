#include "Utils.h"

#include <algorithm>
#include <iostream>
#include <numeric>
#include <queue>
#include <sstream>
#include <string>
#include <unordered_set>
#include <vector>

/**
 * Applies one button to the current displayed value.
 * @param value Current value on the screen.
 * @param button Button instruction without its brackets.
 * @return The value after pressing the button.
 */
static unsigned long long pressButton(const unsigned long long value, const std::string &button) {
    if (button == "bksp") return value / 10;
    if (button == "oct") {
        std::ostringstream octal;
        octal << std::oct << value;
        return std::stoull(octal.str());
    }
    if (button[0] == '*') return value * std::stoull(button.substr(1));
    if (button[0] == '/') return value / std::stoull(button.substr(1));

    if (const auto arrow = button.find("->"); arrow != std::string::npos) {
        std::string digits = std::to_string(value);
        std::ranges::replace(digits, button[0], button[arrow + 2]);
        return std::stoull(digits);
    }
    return std::stoull((value == 0 ? "" : std::to_string(value)) + button);
}

static unsigned long long pressButtonWithLimit(const unsigned long long value, const std::string &button) {
    if (button[0] == '*') {
        const auto factor = std::stoull(button.substr(1));
        return factor != 0 && value > 9999 / factor ? value : value * factor;
    }
    if (button[0] >= '0' && button[0] <= '9' && button.find("->") == std::string::npos) {
        auto result = value;
        for (const char digit: button) {
            result = result * 10 + (digit - '0');
            if (result > 9999) break;
        }
        return result;
    }
    return pressButton(value, button);
}

static std::unordered_set<unsigned long long> nextValues(const std::unordered_set<unsigned long long> &frontier,
                                                         const std::vector<std::string> &buttons,
                                                         std::unordered_set<unsigned long long> &reached) {
    std::unordered_set<unsigned long long> next;
    for (const auto value: frontier) {
        for (const auto &button: buttons) {
            if (const auto result = pressButton(value, button); reached.insert(result).second) next.insert(result);
        }
    }
    return next;
}

/**
 * Sums distinct values reachable from zero in at most three button presses.
 * @param buttons Available button instructions without brackets.
 * @return The sum of the reachable values.
 */
static unsigned long long solvePartOne(const std::vector<std::string> &buttons) {
    std::unordered_set<unsigned long long> reached{0};
    std::unordered_set<unsigned long long> frontier{0};
    for (int presses = 0; presses < 3; ++presses) {
        frontier = nextValues(frontier, buttons, reached);
    }
    return std::accumulate(reached.begin(), reached.end(), 0ULL);
}

/**
 * Sums all distinct values reachable on a four-digit screen.
 * @param buttons Available button instructions without brackets.
 * @return The sum of the reachable values.
 */
static unsigned long long solvePartTwo(const std::vector<std::string> &buttons) {
    std::unordered_set<unsigned long long> reached{0};
    std::queue<unsigned long long> pending;
    pending.push(0);
    while (!pending.empty()) {
        const auto value = pending.front();
        pending.pop();
        for (const auto &button: buttons) {
            if (const auto result = pressButtonWithLimit(value, button);
                result <= 9999 && reached.insert(result).second)
                pending.push(result);
        }
    }
    return std::accumulate(reached.begin(), reached.end(), 0ULL);
}

int main() {
    const auto input = getInputData(5);
    std::istringstream stream(input);
    std::vector<std::string> buttons;
    std::string button;
    while (stream >> button) buttons.push_back(button.substr(1, button.size() - 2));

    std::cout << "Part One: " << solvePartOne(buttons) << '\n';
    std::cout << "Part Two: " << solvePartTwo(buttons) << '\n';
}
