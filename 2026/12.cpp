#include "Utils.h"

#include <algorithm>
#include <array>
#include <functional>
#include <iostream>
#include <limits>
#include <queue>
#include <sstream>
#include <string>
#include <tuple>
#include <unordered_map>
#include <utility>
#include <vector>

struct Room {
    std::vector<std::string> recursive;
    std::vector<std::string> mundane;
};

using Rooms = std::unordered_map<char, Room>;

using Costs = std::array<std::array<long long, 4>, 4>;
using RoomCosts = std::unordered_map<char, Costs>;

static constexpr long long infinity = std::numeric_limits<long long>::max() / 4;
static constexpr std::array<int, 4> dx{0, 1, 0, -1};
static constexpr std::array<int, 4> dy{-1, 0, 1, 0};

static Costs mundaneCosts(const Room &room) {
    const int size = static_cast<int>(room.mundane.size());
    const int middle = size / 2;
    const std::array<std::pair<int, int>, 4> doors{
        {
            {middle, 0}, {size - 1, middle},
            {middle, size - 1}, {0, middle}
        }
    };
    Costs costs;
    for (auto &row: costs) row.fill(infinity);

    for (int side = 0; side < 4; ++side) {
        std::vector distances(size, std::vector<int>(size, -1));
        std::queue<std::pair<int, int> > pending;
        const auto [startX, startY] = doors[side];
        distances[startY][startX] = 0;
        pending.emplace(startX, startY);
        while (!pending.empty()) {
            const auto [x, y] = pending.front();
            pending.pop();
            for (int direction = 0; direction < 4; ++direction) {
                const int nextX = x + dx[direction], nextY = y + dy[direction];
                if (nextX < 0 || nextX >= size || nextY < 0 || nextY >= size ||
                    room.mundane[nextY][nextX] == '#' || distances[nextY][nextX] != -1)
                    continue;
                distances[nextY][nextX] = distances[y][x] + 1;
                pending.emplace(nextX, nextY);
            }
        }
        for (int exit = 0; exit < 4; ++exit) {
            const auto [x, y] = doors[exit];
            if (distances[y][x] >= 0) costs[side][exit] = distances[y][x] + 1LL;
        }
    }
    return costs;
}

static Costs recursiveCosts(const Room &room, const RoomCosts &childCosts) {
    const int size = static_cast<int>(room.recursive.size());
    const int middle = size / 2;
    const std::array<std::pair<int, int>, 4> doors{
        {
            {middle, 0}, {size - 1, middle},
            {middle, size - 1}, {0, middle}
        }
    };
    Costs costs;
    for (auto &row: costs) row.fill(infinity);
    using State = std::tuple<long long, int, int, int>;

    for (int side = 0; side < 4; ++side) {
        std::vector distances(size, std::vector(size, std::array<long long, 4>{
                                                    infinity, infinity, infinity, infinity
                                                }));
        std::priority_queue<State, std::vector<State>, std::greater<> > pending;
        const auto [startX, startY] = doors[side];
        distances[startY][startX][side] = 0;
        pending.emplace(0, startX, startY, side);

        while (!pending.empty()) {
            const auto [distance, x, y, entrance] = pending.top();
            pending.pop();
            if (distance != distances[y][x][entrance]) continue;
            const auto &child = childCosts.at(room.recursive[y][x]);
            for (int exit = 0; exit < 4; ++exit) {
                if (child[entrance][exit] == infinity) continue;
                const long long nextDistance = distance + child[entrance][exit];
                const int nextX = x + dx[exit], nextY = y + dy[exit];
                if (nextX < 0 || nextX >= size || nextY < 0 || nextY >= size) {
                    if (doors[exit] == std::pair{x, y}) costs[side][exit] = std::min(costs[side][exit], nextDistance);
                    continue;
                }
                const int nextEntrance = (exit + 2) % 4;
                if (nextDistance >= distances[nextY][nextX][nextEntrance]) continue;
                distances[nextY][nextX][nextEntrance] = nextDistance;
                pending.emplace(nextDistance, nextX, nextY, nextEntrance);
            }
        }
    }
    return costs;
}

static long long solve(const Rooms &rooms) {
    RoomCosts costs;
    for (const auto &[name, room]: rooms) costs[name] = mundaneCosts(room);
    for (int level = 0; level < 9; ++level) {
        RoomCosts next;
        for (const auto &[name, room]: rooms) next[name] = recursiveCosts(room, costs);
        costs = std::move(next);
    }
    return costs.at('T')[3][1] - 1;
}

int main() {
    const auto input = getInputData(12);
    std::istringstream stream(input);
    Rooms rooms;
    Room *room = nullptr;
    std::string line;
    while (std::getline(stream, line)) {
        if (!line.empty() && line.back() == '\r') line.pop_back();
        if (line.empty()) continue;
        if (line.starts_with("Room \"")) {
            room = &rooms[line[6]];
        } else if (line.find_first_not_of("#.") == std::string::npos) {
            room->mundane.push_back(line);
        } else {
            room->recursive.push_back(line);
        }
    }

    std::cout << "Solution: " << solve(rooms) << '\n';
}
