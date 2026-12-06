#include "Utils.h"

#include <algorithm>
#include <array>
#include <iostream>
#include <queue>
#include <sstream>
#include <string>
#include <unordered_map>
#include <utility>
#include <vector>

using Connections = std::unordered_map<long long, std::vector<long long> >;
using Distances = std::unordered_map<long long, int>;
using Grid = std::vector<std::vector<long long> >;

static Distances distancesFrom(const Connections &connections, const long long start) {
    Distances distances{{start, 0}};
    std::queue<long long> pending;
    pending.push(start);
    while (!pending.empty()) {
        const auto light = pending.front();
        pending.pop();
        for (const auto neighbour: connections.at(light)) {
            if (distances.emplace(neighbour, distances.at(light) + 1).second) pending.push(neighbour);
        }
    }
    return distances;
}

/**
 * Reconstructs the rectangular grid from connections in an arbitrary orientation.
 * @param connections Each light's orthogonally adjacent lights.
 * @return The reconstructed grid.
 */
static Grid buildGrid(const Connections &connections) {
    const auto corner = std::ranges::min_element(connections,
                                                 [](const auto &a, const auto &b) {
                                                     return a.second.size() < b.second.size();
                                                 });
    const auto fromCorner = distancesFrom(connections, corner->first);

    if (corner->second.size() == 1) {
        std::vector<long long> row(connections.size());
        for (const auto &[light, distance]: fromCorner) row[distance] = light;
        return {row};
    }

    long long adjacentCorner = corner->first;
    int width = static_cast<int>(connections.size());
    for (const auto &[light, neighbours]: connections) {
        if (light != corner->first && neighbours.size() == 2 && fromCorner.at(light) < width) {
            adjacentCorner = light;
            width = fromCorner.at(light);
        }
    }
    const auto fromAdjacent = distancesFrom(connections, adjacentCorner);
    int height = 0;
    for (const auto &[light, distance]: fromCorner) {
        const int x = (distance - fromAdjacent.at(light) + width) / 2;
        height = std::max(height, distance - x);
    }

    std::vector grid(height + 1, std::vector<long long>(width + 1));
    for (const auto &[light, distance]: fromCorner) {
        const int x = (distance - fromAdjacent.at(light) + width) / 2;
        grid[distance - x][x] = light;
    }
    return grid;
}

/**
 * Finds the middle light in the grid.
 * @param grid Reconstructed grid in any orientation.
 * @return The ID of the middle light.
 */
static long long solvePartOne(const Grid &grid) {
    return grid[grid.size() / 2][grid[0].size() / 2];
}

/**
 * Finds light 2026's coordinates in the orientation given by lights 1, 2 and 3.
 * @param grid Reconstructed grid in any orientation.
 * @return The coordinates as x,y.
 */
static std::string solvePartTwo(const Grid &grid) {
    std::array<std::pair<int, int>, 4> positions{};
    for (int y = 0; y < static_cast<int>(grid.size()); ++y) {
        for (int x = 0; x < static_cast<int>(grid[y].size()); ++x) {
            const auto light = grid[y][x];
            if (light >= 1 && light <= 3) positions[light - 1] = {x, y};
            if (light == 2026) positions[3] = {x, y};
        }
    }

    const std::array<std::pair<int, int>, 3> known{{{47, 30}, {29, 59}, {56, 35}}};
    for (const bool swapAxes: {false, true}) {
        const int width = static_cast<int>(swapAxes ? grid.size() : grid[0].size());
        const int height = static_cast<int>(swapAxes ? grid[0].size() : grid.size());
        for (const bool flipX: {false, true}) {
            for (const bool flipY: {false, true}) {
                const auto orient = [&](const std::pair<int, int> &position) {
                    int x = swapAxes ? position.second : position.first;
                    int y = swapAxes ? position.first : position.second;
                    if (flipX) x = width - 1 - x;
                    if (flipY) y = height - 1 - y;
                    return std::pair{x, y};
                };
                const auto [anchorX, anchorY] = orient(positions[0]);
                const int offsetX = known[0].first - anchorX;
                const int offsetY = known[0].second - anchorY;
                const auto translate = [&](const std::pair<int, int> &position) {
                    const auto [x, y] = orient(position);
                    return std::pair{x + offsetX, y + offsetY};
                };
                if (translate(positions[1]) != known[1] || translate(positions[2]) != known[2]) continue;
                const auto [x, y] = translate(positions[3]);
                return std::to_string(x) + "," + std::to_string(y);
            }
        }
    }
    return {};
}

int main() {
    const auto input = getInputData(6);
    std::istringstream stream(input);
    Connections connections;
    std::string line;
    while (std::getline(stream, line)) {
        std::istringstream row(line);
        long long light, neighbour;
        char separator;
        row >> light;
        while (row >> separator >> neighbour) {
            auto &neighbours = connections[light];
            if (std::ranges::find(neighbours, neighbour) != neighbours.end()) continue;
            neighbours.push_back(neighbour);
            connections[neighbour].push_back(light);
        }
    }

    const auto grid = buildGrid(connections);
    std::cout << "Part One: " << solvePartOne(grid) << '\n';
    std::cout << "Part Two: " << solvePartTwo(grid) << '\n';
}
