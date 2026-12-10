#include "Utils.h"

#include <algorithm>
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

using Region = std::vector<std::string>;

struct Edge {
    int to;
    int reverse;
    int capacity;
    int cost;
};

struct PositionsHash {
    std::size_t operator()(const std::vector<int> &positions) const {
        std::size_t hash = 0;
        for (const int tile : positions)
            hash ^= std::hash<int>{}(tile) + 0x9e3779b9 + (hash << 6) + (hash >> 2);
        return hash;
    }
};

constexpr int rowOffset[] = {-1, 0, 1, 0};
constexpr int colOffset[] = {0, 1, 0, -1};

/**
 * Parses the blank-line-separated regions into grids.
 * @param input Raw puzzle input.
 * @return The region grids.
 */
static std::vector<Region> parseRegions(const std::string &input) {
    std::vector<Region> regions;
    Region region;
    std::istringstream stream(input);
    std::string line;
    while (std::getline(stream, line)) {
        if (!line.empty() && line.back() == '\r') line.pop_back();
        if (line.empty()) {
            if (!region.empty()) {
                regions.push_back(region);
                region.clear();
            }
        } else {
            region.push_back(line);
        }
    }
    if (!region.empty()) regions.push_back(region);
    return regions;
}

/**
 * Checks whether a grid position is inside the region and not a crystal.
 * @param region Grid to check.
 * @param row Row of the position.
 * @param col Column of the position.
 * @return Whether the position can be entered.
 */
static bool isWalkable(const Region &region, const int row, const int col) {
    return row >= 0 && row < static_cast<int>(region.size()) &&
           col >= 0 && col < static_cast<int>(region[0].size()) && region[row][col] != '#';
}

/**
 * Adds a directed edge and its reverse residual edge to the flow graph.
 * @param graph The flow graph.
 * @param from Starting vertex.
 * @param to Destination vertex.
 * @param capacity Maximum flow along the edge.
 * @param cost Cost per unit of flow.
 */
static void addEdge(std::vector<std::vector<Edge>> &graph, const int from, const int to, const int capacity, const int cost) {
    const int forwardIndex = static_cast<int>(graph[from].size());
    const int reverseIndex = static_cast<int>(graph[to].size());
    graph[from].push_back({to, reverseIndex, capacity, cost});
    graph[to].push_back({from, forwardIndex, 0, -cost});
}

/**
 * Finds the minimum total moves needed to place all robots in distinct shelters.
 * Each unit of flow represents a robot's route; residual edges allow earlier
 * routes to be revised. Robots can follow the resulting routes sequentially,
 * moving the robot nearest a vacant destination first when a route is occupied.
 * @param region Grid containing paths, crystals, robots and shelters.
 * @return Minimum number of moves in the region.
 */
static long long minimumMoves(const Region &region) {
    const int height = static_cast<int>(region.size());
    const int width = static_cast<int>(region[0].size());
    const int source = height * width;
    const int sink = source + 1;
    std::vector<std::vector<Edge>> graph(sink + 1);
    int robots = 0;
    for (const auto &row : region)
        robots += static_cast<int>(std::ranges::count(row, '@'));

    for (int row = 0; row < height; ++row) {
        for (int col = 0; col < width; ++col) {
            if (region[row][col] == '#') continue;
            const int tile = row * width + col;
            if (region[row][col] == '@') addEdge(graph, source, tile, 1, 0);
            if (region[row][col] == 'S') addEdge(graph, tile, sink, 1, 0);
            for (int direction = 0; direction < 4; ++direction) {
                const int nextRow = row + rowOffset[direction];
                const int nextCol = col + colOffset[direction];
                if (isWalkable(region, nextRow, nextCol)) {
                    addEdge(graph, tile, nextRow * width + nextCol, robots, 1);
                }
            }
        }
    }

    long long total = 0;
    for (int flow = 0; flow < robots; ++flow) {
        constexpr int infinity = std::numeric_limits<int>::max();
        std::vector<int> distance(graph.size(), infinity), previousVertex(graph.size(), -1), previousEdge(graph.size());
        std::vector<bool> queued(graph.size());
        std::queue<int> pending;
        distance[source] = 0;
        pending.push(source);
        queued[source] = true;
        while (!pending.empty()) {
            const int vertex = pending.front();
            pending.pop();
            queued[vertex] = false;
            for (int i = 0; i < static_cast<int>(graph[vertex].size()); ++i) {
                const auto &edge = graph[vertex][i];
                if (edge.capacity == 0 || distance[edge.to] <= distance[vertex] + edge.cost) continue;
                distance[edge.to] = distance[vertex] + edge.cost;
                previousVertex[edge.to] = vertex;
                previousEdge[edge.to] = i;
                if (!queued[edge.to]) {
                    pending.push(edge.to);
                    queued[edge.to] = true;
                }
            }
        }
        total += distance[sink];
        for (int vertex = sink; vertex != source; vertex = previousVertex[vertex]) {
            auto &edge = graph[previousVertex[vertex]][previousEdge[vertex]];
            --edge.capacity;
            ++graph[vertex][edge.reverse].capacity;
        }
    }
    return total;
}

/**
 * Finds the shortest broadcast sequence that places every robot in a shelter.
 * A* uses the greatest distance from any robot to its nearest shelter as a
 * lower bound on remaining instructions. Robots move front to back so a robot
 * may enter a tile vacated by another robot.
 * @param region Grid containing paths, crystals, robots and shelters.
 * @return Minimum number of broadcast instructions.
 */
static int minimumBroadcastInstructions(const Region &region) {
    const int height = static_cast<int>(region.size());
    const int width = static_cast<int>(region[0].size());
    std::vector<int> initial;
    constexpr int infinity = std::numeric_limits<int>::max();
    std::vector<int> distance(height * width, infinity);
    std::queue<int> tiles;
    for (int row = 0; row < height; ++row) {
        for (int col = 0; col < width; ++col) {
            const int tile = row * width + col;
            if (region[row][col] == '@') initial.push_back(tile);
            if (region[row][col] == 'S') {
                distance[tile] = 0;
                tiles.push(tile);
            }
        }
    }

    while (!tiles.empty()) {
        const int tile = tiles.front();
        tiles.pop();
        for (int direction = 0; direction < 4; ++direction) {
            const int row = tile / width + rowOffset[direction];
            const int col = tile % width + colOffset[direction];
            if (!isWalkable(region, row, col)) continue;
            const int neighbor = row * width + col;
            if (distance[neighbor] != infinity) continue;
            distance[neighbor] = distance[tile] + 1;
            tiles.push(neighbor);
        }
    }

    const auto estimate = [&](const std::vector<int> &positions) {
        int remaining = 0;
        for (const int tile : positions) remaining = std::max(remaining, distance[tile]);
        return remaining;
    };
    const int initialEstimate = estimate(initial);

    using SearchState = std::tuple<int, int, std::vector<int>>;
    std::priority_queue<SearchState, std::vector<SearchState>, std::greater<>> pending;
    std::unordered_map<std::vector<int>, int, PositionsHash> best;
    pending.emplace(initialEstimate, 0, initial);
    best.emplace(initial, 0);

    while (true) {
        const auto [priority, negativeInstructions, positions] = pending.top();
        pending.pop();
        const int instructions = -negativeInstructions;
        if (best.find(positions)->second != instructions) continue;
        if (estimate(positions) == 0) return instructions;

        for (int direction = 0; direction < 4; ++direction) {
            auto next = positions;
            std::ranges::sort(next, [&](const int a, const int b) {
                const int aProjection = (a / width) * rowOffset[direction] + (a % width) * colOffset[direction];
                const int bProjection = (b / width) * rowOffset[direction] + (b % width) * colOffset[direction];
                return aProjection > bProjection;
            });
            std::vector<bool> occupied(height * width);
            for (const int tile : positions) occupied[tile] = true;
            for (int &tile : next) {
                const int row = tile / width + rowOffset[direction];
                const int col = tile % width + colOffset[direction];
                if (!isWalkable(region, row, col)) continue;
                const int destination = row * width + col;
                if (occupied[destination]) continue;
                occupied[tile] = false;
                occupied[destination] = true;
                tile = destination;
            }
            std::ranges::sort(next);
            const int nextInstructions = instructions + 1;
            const auto previous = best.find(next);
            if (previous != best.end() && previous->second <= nextInstructions) continue;
            best[next] = nextInstructions;
            pending.emplace(nextInstructions + estimate(next), -nextInstructions, std::move(next));
        }
    }
}

/**
 * Multiplies the minimum number of robot moves for each region.
 * @param regions The grids to navigate.
 * @return The product of the minimum move counts.
 */
static long long solvePartOne(const std::vector<Region> &regions) {
    long long product = 1;
    for (const auto &region : regions) product *= minimumMoves(region);
    return product;
}

/**
 * Multiplies the minimum broadcast instruction counts for all regions.
 * @param regions The grids to navigate.
 * @return The product of the minimum instruction counts.
 */
static long long solvePartTwo(const std::vector<Region> &regions) {
    long long product = 1;
    for (const auto &region : regions) product *= minimumBroadcastInstructions(region);
    return product;
}

int main() {
    const auto input = getInputData(10);
    const auto regions = parseRegions(input);

    std::cout << "Part One: " << solvePartOne(regions) << '\n';
    std::cout << "Part Two: " << solvePartTwo(regions) << '\n';
}
