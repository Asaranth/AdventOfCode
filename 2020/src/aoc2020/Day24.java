package aoc2020;

import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.logging.Logger;

/**
 * Day 24: Lobby Layout.
 * <p>
 * Tracks hexagonal floor tile states flipped along path instructions and simulates a hexagonal cellular automaton.
 * Part one parses directional paths to identify tiles flipped to black.
 * Part two simulates 100 days of Conway-like state transitions across the hexagonal grid.
 */
public class Day24 {
    private Day24() {/* This utility class should not be instantiated */}

    private static final Logger LOGGER = Logger.getLogger(Day24.class.getName());

    /**
     * Represents a coordinate in a doubled-coordinate hexagonal grid.
     *
     * @param x the x-axis coordinate
     * @param y the y-axis coordinate
     */
    record Point(int x, int y) {
        /**
         * Translates this point one step in the given hexagonal direction.
         *
         * @param dir the direction string ({@code e}, {@code w}, {@code ne}, {@code nw}, {@code se}, {@code sw})
         * @return the new {@link Point} after the move
         */
        Point move(String dir) {
            return switch (dir) {
                case "e"  -> new Point(x + 2, y);
                case "w"  -> new Point(x - 2, y);
                case "ne" -> new Point(x + 1, y + 1);
                case "nw" -> new Point(x - 1, y + 1);
                case "se" -> new Point(x + 1, y - 1);
                case "sw" -> new Point(x - 1, y - 1);
                default   -> this;
            };
        }

        /**
         * Returns all six immediately adjacent neighbouring coordinates on the hexagonal grid.
         *
         * @return a list containing the six adjacent {@link Point} instances
         */
        List<Point> neighbors() {
            return List.of(
                    new Point(x + 2, y),
                    new Point(x - 2, y),
                    new Point(x + 1, y + 1),
                    new Point(x - 1, y + 1),
                    new Point(x + 1, y - 1),
                    new Point(x - 1, y - 1)
            );
        }
    }

    /**
     * Parses a line of concatenated direction identifiers into the destination {@link Point}.
     *
     * @param line the unseparated direction string (e.g. {@code sesenwnene...})
     * @return the destination {@link Point} reached from the origin {@code (0, 0)}
     */
    private static Point parseTile(String line) {
        Point current = new Point(0, 0);
        int i = 0;
        while (i < line.length()) {
            char c = line.charAt(i);
            if (c == 'e' || c == 'w') {
                current = current.move(String.valueOf(c));
                i++;
            } else {
                String dir = line.substring(i, i + 2);
                current = current.move(dir);
                i += 2;
            }
        }
        return current;
    }

    /**
     * Identifies all black tiles resulting from following and flipping each path instruction in the input.
     *
     * @param input the puzzle input containing path lines
     * @return the set of coordinates representing currently black tiles
     */
    private static Set<Point> getInitialBlackTiles(String input) {
        Set<Point> blackTiles = new HashSet<>();
        for (String line : input.lines().toList()) {
            Point tile = parseTile(line.strip());
            if (!blackTiles.add(tile)) blackTiles.remove(tile);
        }
        return blackTiles;
    }

    /**
     * Simulates a single day of hexagonal state transitions.
     * <p>
     * A black tile remains black if it has 1 or 2 black neighbours; otherwise it flips to white.
     * A white tile flips to black if it has exactly 2 black neighbours.
     *
     * @param blackTiles the set of active black tiles before the cycle
     * @return the new set of active black tiles after the day's transitions
     */
    private static Set<Point> runDailyCycle(Set<Point> blackTiles) {
        Map<Point, Integer> neighborCounts = new HashMap<>();
        for (Point tile : blackTiles) {
            for (Point neighbor : tile.neighbors()) {
                neighborCounts.merge(neighbor, 1, Integer::sum);
            }
        }

        Set<Point> nextBlackTiles = new HashSet<>();
        for (Map.Entry<Point, Integer> entry : neighborCounts.entrySet()) {
            Point p = entry.getKey();
            int count = entry.getValue();
            boolean isBlack = blackTiles.contains(p);

            if (count == 2 || (isBlack && count == 1)) {
                nextBlackTiles.add(p);
            }
        }
        return nextBlackTiles;
    }

    /**
     * Solves Part Two by simulating the hexagonal cellular automaton for 100 days.
     *
     * @param initialBlackTiles the starting set of black tile coordinates
     * @return the total number of black tiles after 100 days
     */
    private static int solvePartTwo(Set<Point> initialBlackTiles) {
        Set<Point> blackTiles = new HashSet<>(initialBlackTiles);
        for (int day = 0; day < 100; day++) {
            blackTiles = runDailyCycle(blackTiles);
        }
        return blackTiles.size();
    }

    public static void run() {
        String input = Utils.getInputData(24).strip();
        Set<Point> blackTiles = getInitialBlackTiles(input);

        LOGGER.info(() -> "Part One: " + blackTiles.size());
        LOGGER.info(() -> "Part Two: " + solvePartTwo(blackTiles));
    }
}
