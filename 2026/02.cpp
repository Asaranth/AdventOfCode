#include "Utils.h"

#include <iostream>
#include <string_view>

/**
 * Follows the instructions forward through the repeating waypoint pattern.
 * @param input Waypoint instructions, optionally separated by line endings.
 * @return The total distance traveled from the first r waypoint.
 */
static long long solvePartOne(const std::string &input) {
    constexpr std::string_view waypoints = "roygbv";
    std::size_t current = 0;
    long long distance = 0;

    for (const char instruction: input) {
        if (instruction == '\n' || instruction == '\r') continue;
        const auto next = waypoints.find(instruction);
        const auto moves = (next + waypoints.size() - current - 1) % waypoints.size() + 1;
        distance += moves;
        current = next;
    }
    return distance;
}

/**
 * Calculates the maximum distance by subtracting the greatest reverse-cycle
 * distance from the six moves available for each instruction.
 * @param input Waypoint instructions, optionally separated by line endings.
 * @return The greatest possible distance traveled from the first r waypoint.
 */
static long long solvePartTwo(const std::string &input) {
    constexpr std::string_view waypoints = "roygbv";
    long long distance = 0;
    std::size_t greatestLoss = 0;

    for (const char instruction: input) {
        if (instruction == '\n' || instruction == '\r') continue;
        const auto waypoint = waypoints.find(instruction);
        const auto loss = (waypoints.size() - waypoint) % waypoints.size();
        if (loss > greatestLoss) greatestLoss = loss;
        distance += waypoints.size();
    }
    return distance - static_cast<long long>(greatestLoss);
}

int main() {
    const auto input = getInputData(2);

    std::cout << "Part One: " << solvePartOne(input) << '\n';
    std::cout << "Part Two: " << solvePartTwo(input) << '\n';
}