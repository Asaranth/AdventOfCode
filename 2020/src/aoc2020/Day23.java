package aoc2020;

import java.util.List;
import java.util.logging.Logger;

/**
 * Day 23: Crab Cups.
 * <p>
 * Simulates the circular cup-shuffling game played with the crab.
 * Part one simulates 100 moves on the 9 initial cups and concatenates cup labels clockwise after cup 1.
 * Part two expands the circle to 1,000,000 cups, simulates 10,000,000 moves, and computes the product
 * of the two cup labels immediately clockwise of cup 1.
 */
public class Day23 {
    private Day23() {/* This utility class should not be instantiated */}

    private static final Logger LOGGER = Logger.getLogger(Day23.class.getName());

    /**
     * Simulates the Crab Cups game for a given total number of cups and moves using a circular successor array.
     *
     * @param cups the starting cup labels
     * @param totalCups the total number of cups in the circle
     * @param moves the number of moves to simulate
     * @return an array where {@code next[cup]} stores the label of the cup immediately clockwise of {@code cup}
     */
    private static int[] simulateGame(List<Integer> cups, int totalCups, int moves) {
        int[] next = new int[totalCups + 1];

        for (int i = 0; i < cups.size() - 1; i++) {
            next[cups.get(i)] = cups.get(i + 1);
        }

        if (totalCups > cups.size()) {
            next[cups.getLast()] = cups.size() + 1;
            for (int i = cups.size() + 1; i < totalCups; i++) {
                next[i] = i + 1;
            }
            next[totalCups] = cups.getFirst();
        } else {
            next[cups.getLast()] = cups.getFirst();
        }

        int current = cups.getFirst();

        for (int move = 0; move < moves; move++) {
            int p1 = next[current];
            int p2 = next[p1];
            int p3 = next[p2];

            next[current] = next[p3];

            int dest = current - 1;
            if (dest < 1) dest = totalCups;
            while (dest == p1 || dest == p2 || dest == p3) {
                dest--;
                if (dest < 1) dest = totalCups;
            }

            next[p3] = next[dest];
            next[dest] = p1;

            current = next[current];
        }

        return next;
    }

    /**
     * Solves Part One by simulating 100 moves on the initial cups and returning the order after cup 1.
     *
     * @param cups the starting cup labels
     * @return a string of cup labels in clockwise order starting immediately after cup 1
     */
    private static String solvePartOne(List<Integer> cups) {
        int[] next = simulateGame(cups, cups.size(), 100);

        StringBuilder result = new StringBuilder();
        int curr = next[1];
        while (curr != 1) {
            result.append(curr);
            curr = next[curr];
        }

        return result.toString();
    }

    /**
     * Solves Part Two by expanding the circle to 1,000,000 cups, simulating 10,000,000 moves,
     * and calculating the product of the two cups immediately clockwise of cup 1.
     *
     * @param cups the starting cup labels
     * @return the product of the two cup labels clockwise of cup 1
     */
    private static long solvePartTwo(List<Integer> cups) {
        int[] next = simulateGame(cups, 1_000_000, 10_000_000);
        long first = next[1];
        long second = next[(int) first];
        return first * second;
    }

    public static void run() {
        String input = Utils.getInputData(23).strip();
        List<Integer> cups = input.chars().map(c -> c - '0').boxed().toList();

        LOGGER.info(() -> "Part One: " + solvePartOne(cups));
        LOGGER.info(() -> "Part Two: " + solvePartTwo(cups));
    }
}
