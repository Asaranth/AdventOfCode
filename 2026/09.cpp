#include "Utils.h"

#include <array>
#include <bit>
#include <iostream>
#include <queue>
#include <sstream>
#include <stdexcept>
#include <string>
#include <utility>
#include <vector>

using Grid = std::vector<std::string>;
using Candidates = std::vector<std::vector<int>>;

constexpr std::array<char, 6> shapes = {'|', '-', 'F', '7', 'L', 'J'};
constexpr std::array<int, 6> connections = {5, 10, 6, 12, 3, 9};
constexpr std::array<int, 6> times = {2, 3, 5, 7, 11, 13};
constexpr std::array<int, 4> rowOffset = {-1, 0, 1, 0};
constexpr std::array<int, 4> colOffset = {0, 1, 0, -1};

/**
 * Parses the mainboard into rows of tiles.
 * @param input Raw puzzle input.
 * @return The mainboard grid.
 */
static Grid parseGrid(const std::string &input) {
    Grid grid;
    std::istringstream stream(input);
    std::string row;
    while (std::getline(stream, row)) {
        if (!row.empty() && row.back() == '\r') row.pop_back();
        if (!row.empty()) grid.push_back(row);
    }
    return grid;
}

/**
 * Removes shapes that cannot match the neighbouring tiles until no more can be deduced.
 * @param grid Mainboard containing traces and obstructions.
 * @param candidates Possible shapes for each tile; narrowed in place.
 * @return Whether every trace still has at least one possible shape.
 */
static bool propagate(const Grid &grid, Candidates &candidates) {
    const int height = static_cast<int>(grid.size());
    const int width = static_cast<int>(grid[0].size());
    std::queue<int> pending;
    for (int row = 0; row < height; ++row)
        for (int col = 0; col < width; ++col)
            if (grid[row][col] != '#') pending.push(row * width + col);

    while (!pending.empty()) {
        const int row = pending.front() / width;
        const int col = pending.front() % width;
        pending.pop();
        int remaining = candidates[row][col];
        for (int shape = 0; shape < 6; ++shape) {
            if (!(remaining & (1 << shape))) continue;
            for (int direction = 0; direction < 4; ++direction) {
                const int nextRow = row + rowOffset[direction];
                const int nextCol = col + colOffset[direction];
                const bool connected = connections[shape] & (1 << direction);
                bool supported = false;
                if (nextRow < 0 || nextRow >= height || nextCol < 0 || nextCol >= width ||
                    grid[nextRow][nextCol] == '#') {
                    supported = !connected;
                } else {
                    for (int neighbour = 0; neighbour < 6; ++neighbour) {
                        if ((candidates[nextRow][nextCol] & (1 << neighbour)) &&
                            static_cast<bool>(connections[neighbour] & (1 << ((direction + 2) % 4))) == connected) {
                            supported = true;
                            break;
                        }
                    }
                }
                if (!supported) {
                    remaining &= ~(1 << shape);
                    break;
                }
            }
        }
        if (!remaining) return false;
        if (remaining == candidates[row][col]) continue;
        candidates[row][col] = remaining;
        for (int direction = 0; direction < 4; ++direction) {
            const int nextRow = row + rowOffset[direction];
            const int nextCol = col + colOffset[direction];
            if (nextRow >= 0 && nextRow < height && nextCol >= 0 && nextCol < width &&
                grid[nextRow][nextCol] != '#') pending.push(nextRow * width + nextCol);
        }
    }
    return true;
}

/**
 * Finds the initially deducible shapes shared by both parts.
 * @param grid The damaged mainboard.
 * @return Possible shapes for each tile after local deductions.
 */
static Candidates repairMainboard(const Grid &grid) {
    Candidates candidates(grid.size(), std::vector<int>(grid[0].size()));
    for (int row = 0; row < static_cast<int>(grid.size()); ++row) {
        for (int col = 0; col < static_cast<int>(grid[row].size()); ++col) {
            if (grid[row][col] == '.') candidates[row][col] = 63;
            else for (int shape = 0; shape < 6; ++shape)
                if (grid[row][col] == shapes[shape]) candidates[row][col] = 1 << shape;
        }
    }
    if (!propagate(grid, candidates)) throw std::runtime_error("Invalid mainboard");
    return candidates;
}

/**
 * Totals the print time of all tiles with a single known shape.
 * @param candidates Possible shapes for each tile.
 * @return The print time in microseconds.
 */
static long long printTime(const Candidates &candidates) {
    long long total = 0;
    for (int row = 0; row < static_cast<int>(candidates.size()); ++row) {
        for (int col = 0; col < static_cast<int>(candidates[row].size()); ++col) {
            for (int shape = 0; shape < 6; ++shape) {
                if (candidates[row][col] == (1 << shape)) {
                    total += times[shape] * (1LL + row + 1000LL * col);
                }
            }
        }
    }
    return total;
}

/**
 * Searches for a complete repair whose traces form one circuit.
 * @param grid Mainboard containing traces and obstructions.
 * @param candidates Possible shapes, replaced with a solution when found.
 * @return Whether a single-circuit repair exists.
 */
static bool completeCircuit(const Grid &grid, Candidates &candidates) {
    if (!propagate(grid, candidates)) return false;
    const int height = static_cast<int>(grid.size());
    const int width = static_cast<int>(grid[0].size());
    const int size = height * width;
    std::vector<int> parent(size), componentSize(size, 1);
    int traces = 0;
    for (int i = 0; i < size; ++i) {
        parent[i] = i;
        if (grid[i / width][i % width] != '#') ++traces;
    }
    const auto root = [&](int node) {
        while (parent[node] != node) node = parent[node];
        return node;
    };
    const auto edgeOptions = [&](int row, int col, int direction) {
        int options = 0;
        for (int shape = 0; shape < 6; ++shape)
            if (candidates[row][col] & (1 << shape))
                options |= (connections[shape] & (1 << direction)) ? 1 : 2;
        return options;
    };
    for (int row = 0; row < height; ++row) {
        for (int col = 0; col < width; ++col) {
            if (grid[row][col] == '#') continue;
            for (int direction : {1, 2}) {
                const int nr = row + rowOffset[direction], nc = col + colOffset[direction];
                if (nr >= height || nc >= width || grid[nr][nc] == '#' || edgeOptions(row, col, direction) != 1) continue;
                const int a = root(row * width + col), b = root(nr * width + nc);
                if (a == b) {
                    if (componentSize[a] != traces) return false;
                } else {
                    parent[b] = a;
                    componentSize[a] += componentSize[b];
                }
            }
        }
    }

    // A possible edge closing a proper forced path would create a separate loop.
    bool narrowed = false;
    for (int row = 0; row < height; ++row) {
        for (int col = 0; col < width; ++col) {
            if (grid[row][col] == '#') continue;
            for (int direction : {1, 2}) {
                const int nr = row + rowOffset[direction], nc = col + colOffset[direction];
                if (nr >= height || nc >= width || grid[nr][nc] == '#' || edgeOptions(row, col, direction) != 3) continue;
                const int a = root(row * width + col);
                if (a != root(nr * width + nc) || componentSize[a] == traces) continue;
                for (int shape = 0; shape < 6; ++shape)
                    if (connections[shape] & (1 << direction)) candidates[row][col] &= ~(1 << shape);
                narrowed = true;
            }
        }
    }
    if (narrowed) return completeCircuit(grid, candidates);

    // All traces must be reachable through edges that remain possible.
    std::vector<bool> visited(size);
    std::queue<int> pending;
    for (int i = 0; i < size; ++i) if (grid[i / width][i % width] != '#') {
        pending.push(i);
        visited[i] = true;
        break;
    }
    int reached = 0;
    while (!pending.empty()) {
        const int tile = pending.front();
        pending.pop();
        ++reached;
        const int row = tile / width, col = tile % width;
        for (int direction = 0; direction < 4; ++direction) {
            const int nr = row + rowOffset[direction], nc = col + colOffset[direction];
            if (nr < 0 || nr >= height || nc < 0 || nc >= width || grid[nr][nc] == '#' ||
                visited[nr * width + nc] || !(edgeOptions(row, col, direction) & 1)) continue;
            visited[nr * width + nc] = true;
            pending.push(nr * width + nc);
        }
    }
    if (reached != traces) return false;

    int bestRow = -1, bestCol = -1, bestCount = 7;
    for (int row = 0; row < height; ++row) for (int col = 0; col < width; ++col) {
        const int count = std::popcount(static_cast<unsigned>(candidates[row][col]));
        if (count > 1 && count < bestCount) {
            bestRow = row;
            bestCol = col;
            bestCount = count;
        }
    }
    if (bestRow == -1) return true;
    const int choices = candidates[bestRow][bestCol];
    for (int shape = 0; shape < 6; ++shape) if (choices & (1 << shape)) {
        auto attempt = candidates;
        attempt[bestRow][bestCol] = 1 << shape;
        if (completeCircuit(grid, attempt)) {
            candidates = std::move(attempt);
            return true;
        }
    }
    return false;
}

/**
 * Completes the board as one circuit and calculates its print time.
 * @param grid The damaged mainboard.
 * @param candidates The initially repaired candidates.
 * @return The complete board's print time in microseconds.
 */
static long long solvePartTwo(const Grid &grid, Candidates candidates) {
    if (!completeCircuit(grid, candidates)) throw std::runtime_error("No single-circuit repair found");
    return printTime(candidates);
}

int main() {
    const auto input = getInputData(9);
    const auto grid = parseGrid(input);
    const auto candidates = repairMainboard(grid);

    std::cout << "Part One: " << printTime(candidates) << '\n';
    std::cout << "Part Two: " << solvePartTwo(grid, candidates) << '\n';
}