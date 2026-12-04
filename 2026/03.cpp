#include "Utils.h"

#include <iostream>
#include <sstream>
#include <string>
#include <vector>

/**
 * Counts grid-aligned squares whose four corners are trees.
 * @param grid Forest grid containing trees (#) and ground (.).
 * @return The number of grid-aligned squares.
 */
static long long solvePartOne(const std::vector<std::string> &grid) {
    long long squares = 0;
    for (std::size_t y = 0; y < grid.size(); ++y) {
        for (std::size_t x = 0; x < grid[y].size(); ++x) {
            if (grid[y][x] != '#') continue;
            for (std::size_t side = 1; x + side < grid[y].size() && y + side < grid.size(); ++side) {
                if (grid[y][x + side] == '#' && grid[y + side][x] == '#' &&
                    grid[y + side][x + side] == '#') ++squares;
            }
        }
    }
    return squares;
}

/**
 * Counts squares of any rotation by checking perpendicular side offsets
 * from each square's topmost tree.
 * @param grid Forest grid containing trees (#) and ground (.).
 * @return The number of squares in any orientation.
 */
static long long solvePartTwo(const std::vector<std::string> &grid) {
    long long squares = 0;
    for (std::size_t y = 0; y < grid.size(); ++y) {
        for (std::size_t x = 0; x < grid[y].size(); ++x) {
            if (grid[y][x] != '#') continue;
            for (std::size_t dx = 1; x + dx < grid[y].size() && y + dx < grid.size(); ++dx) {
                for (std::size_t dy = 0; dy <= x && y + dx + dy < grid.size(); ++dy) {
                    if (grid[y + dy][x + dx] == '#' && grid[y + dx][x - dy] == '#' &&
                        grid[y + dx + dy][x + dx - dy] == '#') ++squares;
                }
            }
        }
    }
    return squares;
}

int main() {
    const auto input = getInputData(3);
    std::istringstream stream(input);
    std::vector<std::string> grid;
    std::string row;
    while (std::getline(stream, row)) {
        if (!row.empty() && row.back() == '\r') row.pop_back();
        grid.push_back(row);
    }

    std::cout << "Part One: " << solvePartOne(grid) << '\n';
    std::cout << "Part Two: " << solvePartTwo(grid) << '\n';
    return 0;
}
