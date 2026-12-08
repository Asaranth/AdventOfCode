#include "Utils.h"

#include <cstdint>
#include <iostream>
#include <sstream>
#include <string>

struct Config {
    std::string seed;
    std::int64_t start;
    int length;
};

/**
 * Parses the seed and password parameters from the puzzle input.
 * @param input Raw puzzle input.
 * @return The password configuration.
 */
Config parseConfig(const std::string& input) {
    Config config{};

    std::istringstream stream(input);
    std::string line;

    while (std::getline(stream, line)) {
        const auto seperator = line.find(':');

        if (seperator == std::string::npos) continue;

        std::string key = line.substr(0, seperator);
        std::string value = line.substr(seperator + 1);

        auto start = value.find_first_not_of(" \t");
        value = start == std::string::npos ? "" : value.substr(start);

        if (key == "Seed") config.seed = value;
        else if (key == "Password start") config.start = std::stoll(value);
        else if (key == "Password length") config.length = std::stoi(value);
    }

    return config;
}

/**
 * Finds a password without constructing the expanded string.
 * Each position is traced backwards through the reversed sections to the seed.
 * @param config Seed and password length.
 * @param start One-based position of the first password character.
 * @return The requested password.
 */
static std::string solvePassword(const Config &config, const std::int64_t start) {
    const auto seedLength = static_cast<std::int64_t>(config.seed.size());
    const auto lengthAfter = [seedLength](const std::int64_t step) {
        return seedLength + step * (step + 1) / 2;
    };

    std::string password;
    for (int i = 0; i < config.length; ++i) {
        auto position = start + i;
        while (position > seedLength) {
            std::int64_t low = 1;
            std::int64_t high = 1;
            while (lengthAfter(high) < position) high *= 2;
            while (low < high) {
                const auto mid = low + (high - low) / 2;
                if (lengthAfter(mid) < position) low = mid + 1;
                else high = mid;
            }
            const auto offset = position - lengthAfter(low - 1);
            position = 2 * low - offset;
        }
        password += config.seed[static_cast<std::size_t>(position - 1)];
    }
    return password;
}

int main() {
    const auto input = getInputData(8);
    const Config config = parseConfig(input);

    std::cout << "Solve Part One: " << solvePassword(config, config.start) << '\n';
    std::cout << "Solve Part Two: " << solvePassword(config, config.start + 100000000000000LL) << '\n';
}