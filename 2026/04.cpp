#include "Utils.h"

#include <iostream>
#include <sstream>
#include <string>
#include <vector>

/**
 * Finds the shortest instruction sequence compatible with a damaged barcode.
 * @param barcode Barcode with unknown colours marked by ?.
 * @return The minimum number of instructions.
 */
static std::size_t minimumInstructions(const std::string &barcode) {
    for (std::size_t length = 1; length <= barcode.size(); ++length) {
        std::string instructions(length, '?');
        bool compatible = true;
        for (std::size_t i = 0; i < barcode.size(); ++i) {
            if (barcode[i] == '?') continue;
            char &colour = instructions[i % length];
            if (colour != '?' && colour != barcode[i]) {
                compatible = false;
                break;
            }
            colour = barcode[i];
        }
        if (compatible) return length;
    }
    return 0;
}

/**
 * Finds the shortest repeating instructions compatible with each barcode.
 * @param barcodes Damaged barcodes, with unknown colours marked by ?.
 * @return The total minimum number of instructions.
 */
static std::size_t solvePartOne(const std::vector<std::string> &barcodes) {
    std::size_t total = 0;
    for (const auto &barcode: barcodes) {
        total += minimumInstructions(barcode);
    }
    return total;
}

/**
 * Finds the shortest instructions for the concatenated barcode.
 * @param barcodes Lines of the damaged barcode.
 * @return The minimum number of instructions.
 */
static std::size_t solvePartTwo(const std::vector<std::string> &barcodes) {
    std::string barcode;
    for (const auto &line: barcodes) barcode += line;
    return minimumInstructions(barcode);
}

int main() {
    const auto input = getInputData(4);
    std::istringstream stream(input);
    std::vector<std::string> barcodes;
    std::string barcode;
    while (std::getline(stream, barcode)) {
        if (!barcode.empty() && barcode.back() == '\r') barcode.pop_back();
        barcodes.push_back(barcode);
    }

    std::cout << "Part One: " << solvePartOne(barcodes) << '\n';
    std::cout << "Part Two: " << solvePartTwo(barcodes) << '\n';
}
