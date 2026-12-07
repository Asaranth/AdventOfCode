#include "Utils.h"

#include <algorithm>
#include <cmath>
#include <iostream>
#include <map>
#include <sstream>
#include <stdexcept>
#include <string>
#include <unordered_map>
#include <utility>
#include <vector>

struct Point {
    double x;
    double y;

    /** Returns whole-number coordinates as a comma-separated pair. */
    std::string print() const {
        return std::to_string(std::llround(x)) + ',' + std::to_string(std::llround(y));
    }
};

struct Instruction {
    enum class Type { Absolute, Offset, Between } type;
    std::string name;
    Point point{};
    std::string first;
    std::string second;
};

using Instructions = std::vector<Instruction>;

/**
 * Parses named absolute coordinates, offsets, and midpoint instructions.
 * Connects locations that share the same midpoint endpoints.
 * @param input Raw puzzle input, with one instruction per line.
 * @return All instructions, including multiple instructions for a location.
 */
static Instructions parseInput(const std::string &input) {
    Instructions instructions;
    std::istringstream lines(input);
    std::string line;
    while (std::getline(lines, line)) {
        if (line.empty() || line == "\r") continue;
        std::istringstream words(line);
        std::string name, word;
        words >> name >> word >> word;
        Instruction instruction;
        instruction.name = name;
        if (word == "at") {
            instruction.type = Instruction::Type::Absolute;
            char comma;
            words >> instruction.point.x >> comma >> instruction.point.y;
        } else if (word == "between") {
            instruction.type = Instruction::Type::Between;
            words >> instruction.first >> word >> instruction.second;
        } else {
            instruction.type = Instruction::Type::Offset;
            std::istringstream coordinates(word);
            char comma;
            coordinates >> instruction.point.x >> comma >> instruction.point.y;
            words >> word >> instruction.first;
        }
        instructions.push_back(instruction);
    }

    std::map<std::pair<std::string, std::string>, std::string> midpoints;
    Instructions equivalentMidpoints;
    for (const auto &instruction : instructions) {
        if (instruction.type != Instruction::Type::Between) continue;
        const auto endpoints = std::minmax(instruction.first, instruction.second);
        const auto [midpoint, inserted] = midpoints.try_emplace(
            std::make_pair(endpoints.first, endpoints.second), instruction.name);
        if (!inserted) {
            equivalentMidpoints.push_back({Instruction::Type::Offset, instruction.name, {}, midpoint->second, {}});
        }
    }
    instructions.insert(instructions.end(), equivalentMidpoints.begin(), equivalentMidpoints.end());
    return instructions;
}

/**
 * Resolves known locations, then combines equations to eliminate unknowns if needed.
 * @param name Name of the location to resolve.
 * @param instructions Parsed location relationships.
 * @return The coordinates of the named location.
 */
static Point resolveLocation(const std::string &name, const Instructions &instructions) {
    std::unordered_map<std::string, Point> resolved;
    bool changed = true;
    while (changed && !resolved.contains(name)) {
        changed = false;
        for (const auto &instruction : instructions) {
            const auto location = resolved.find(instruction.name);
            if (instruction.type == Instruction::Type::Absolute) {
                changed |= resolved.try_emplace(instruction.name, instruction.point).second;
            } else if (instruction.type == Instruction::Type::Offset) {
                const auto base = resolved.find(instruction.first);
                if (base != resolved.end() && location == resolved.end()) {
                    changed |= resolved.try_emplace(instruction.name, Point{base->second.x + instruction.point.x,
                        base->second.y + instruction.point.y}).second;
                } else if (location != resolved.end() && base == resolved.end()) {
                    changed |= resolved.try_emplace(instruction.first, Point{location->second.x - instruction.point.x,
                        location->second.y - instruction.point.y}).second;
                }
            } else {
                const auto first = resolved.find(instruction.first);
                const auto second = resolved.find(instruction.second);
                if (first != resolved.end() && second != resolved.end() && location == resolved.end()) {
                    changed |= resolved.try_emplace(instruction.name, Point{(first->second.x + second->second.x) / 2,
                        (first->second.y + second->second.y) / 2}).second;
                } else if (location != resolved.end() && second != resolved.end() && first == resolved.end()) {
                    changed |= resolved.try_emplace(instruction.first, Point{2 * location->second.x - second->second.x,
                        2 * location->second.y - second->second.y}).second;
                } else if (location != resolved.end() && first != resolved.end() && second == resolved.end()) {
                    changed |= resolved.try_emplace(instruction.second, Point{2 * location->second.x - first->second.x,
                        2 * location->second.y - first->second.y}).second;
                }
            }
        }
    }
    if (const auto found = resolved.find(name); found != resolved.end()) return found->second;

    // Put the requested location last so other unknowns are eliminated first.
    std::unordered_map<std::string, int> indices;
    for (const auto &instruction : instructions) {
        for (const auto &location : {instruction.name, instruction.first, instruction.second}) {
            if (!location.empty() && location != name && !resolved.contains(location) && !indices.contains(location)) {
                indices.emplace(location, static_cast<int>(indices.size()));
            }
        }
    }
    const int target = static_cast<int>(indices.size());
    indices.emplace(name, target);

    struct Equation {
        std::map<int, long double> coefficients;
        long double x = 0;
        long double y = 0;
    };
    std::vector<Equation> pivots(indices.size());
    constexpr long double epsilon = 1e-12L;

    for (const auto &instruction : instructions) {
        Equation equation;
        const auto add = [&](const std::string &location, long double coefficient) {
            if (const auto known = resolved.find(location); known != resolved.end()) {
                equation.x -= coefficient * known->second.x;
                equation.y -= coefficient * known->second.y;
            } else {
                equation.coefficients[indices.at(location)] += coefficient;
            }
        };
        if (instruction.type == Instruction::Type::Absolute) {
            equation.x = instruction.point.x;
            equation.y = instruction.point.y;
            add(instruction.name, 1);
        } else if (instruction.type == Instruction::Type::Offset) {
            equation.x = instruction.point.x;
            equation.y = instruction.point.y;
            add(instruction.name, 1);
            add(instruction.first, -1);
        } else {
            add(instruction.name, 2);
            add(instruction.first, -1);
            add(instruction.second, -1);
        }

        while (!equation.coefficients.empty()) {
            const auto first = equation.coefficients.begin();
            const int index = first->first;
            const long double factor = first->second;
            if (std::abs(factor) < epsilon) {
                equation.coefficients.erase(first);
                continue;
            }
            if (pivots[index].coefficients.empty()) {
                for (auto &[variable, coefficient] : equation.coefficients) coefficient /= factor;
                equation.x /= factor;
                equation.y /= factor;
                pivots[index] = std::move(equation);
                break;
            }
            for (const auto &[variable, coefficient] : pivots[index].coefficients) {
                equation.coefficients[variable] -= factor * coefficient;
            }
            equation.coefficients.erase(index);
            equation.x -= factor * pivots[index].x;
            equation.y -= factor * pivots[index].y;
        }
        if (!pivots[target].coefficients.empty()) {
            return {static_cast<double>(pivots[target].x), static_cast<double>(pivots[target].y)};
        }
    }
    throw std::runtime_error("Unable to resolve location: " + name);
}

int main() {
    const auto input = getInputData(7);
    const auto instructions = parseInput(input);

    std::cout << "Part One: " << resolveLocation("SHOVEL", instructions).print() << '\n';
    std::cout << "Part Two: " << resolveLocation("X", instructions).print() << '\n';
}