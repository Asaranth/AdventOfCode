package aoc2020;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.logging.Logger;

/**
 * Day 20: Jurassic Jigsaw.
 * <p>
 * Reassembles a scrambled satellite image composed of square tiles by matching adjacent boundary edges.
 * Part one identifies corner tiles with only two matching neighbours and computes the product of their IDs.
 * Part two arranges the complete tile grid, strips borders, and searches for sea monster patterns across all orientations.
 */
public class Day20 {
    private Day20() {/* This utility class should not be instantiated */}

    private static final Logger LOGGER = Logger.getLogger(Day20.class.getName());

    private static final String[] MONSTER_PATTERN = {
            "                  # ",
            "#    ##    ##    ###",
            " #  #  #  #  #  #   "
    };

    /**
     * Represents an image tile with a unique numeric ID and a 2D character grid.
     *
     * @param id the unique tile identifier
     * @param grid the 2D character grid representing pixel data
     */
    private record Tile(long id, char[][] grid) {}

    /**
     * Parses the puzzle input into a list of {@link Tile} instances by splitting double-newline blocks.
     *
     * @param input the raw puzzle input string
     * @return the list of parsed tiles
     */
    private static List<Tile> parseTiles(String input) {
        List<Tile> tiles = new ArrayList<>();

        for (String block : input.strip().split("\\R\\R")) {
            String[] lines = block.split("\\R");
            long id = Long.parseLong(lines[0].replaceAll("\\D", ""));
            char[][] grid = Arrays.stream(lines).skip(1).map(String::toCharArray).toArray(char[][]::new);
            tiles.add(new Tile(id, grid));
        }

        return tiles;
    }

    /**
     * Constructs an adjacency map linking each tile ID to the set of IDs of all tiles sharing a matching edge.
     *
     * @param tiles the list of all available tiles
     * @return a map from each tile ID to its adjacent neighbour tile IDs
     */
    private static Map<Long, Set<Long>> buildNeighborMap(List<Tile> tiles) {
        Map<Long, Set<Long>> neighbors = new HashMap<>();

        for (Tile tile : tiles)
            neighbors.put(tile.id(), new HashSet<>());

        for (int i = 0; i < tiles.size(); i++) {
            Tile first = tiles.get(i);

            for (int j = i + 1; j < tiles.size(); j++) {
                Tile second = tiles.get(j);

                if (tilesMatch(first, second)) {
                    neighbors.get(first.id()).add(second.id());
                    neighbors.get(second.id()).add(first.id());
                }
            }
        }

        return neighbors;
    }

    /**
     * Checks whether two tiles share at least one matching edge in either forward or reversed orientation.
     *
     * @param first the first tile
     * @param second the second tile
     * @return {@code true} if the tiles share a compatible edge, {@code false} otherwise
     */
    private static boolean tilesMatch(Tile first, Tile second) {
        for (String firstEdge : edges(first.grid())) {
            for (String secondEdge : edges(second.grid())) {
                if (firstEdge.equals(secondEdge) || firstEdge.equals(reverse(secondEdge)))
                    return true;
            }
        }

        return false;
    }

    /**
     * Extracts the four perimeter edge strings (top, right, bottom, left) of a character grid.
     *
     * @param grid the 2D character grid
     * @return a list containing the top, right, bottom, and left edge strings in order
     */
    private static List<String> edges(char[][] grid) {
        StringBuilder left = new StringBuilder();
        StringBuilder right = new StringBuilder();

        for (char[] row : grid) {
            left.append(row[0]);
            right.append(row[row.length - 1]);
        }

        return List.of(new String(grid[0]), right.toString(), new String(grid[grid.length - 1]), left.toString());
    }

    /**
     * Reverses the given string.
     *
     * @param value the string to reverse
     * @return the reversed string
     */
    private static String reverse(String value) {
        return new StringBuilder(value).reverse().toString();
    }

    /**
     * Recursively arranges oriented tiles into a complete grid using backtracking.
     *
     * @param tiles the pool of available tiles
     * @param neighbors the precomputed tile adjacency map
     * @param assembledTiles the 2D array representing the assembling tile grid
     * @param usedTileIds the set of tile IDs already placed in the grid
     * @param position the 1D linear cell index currently being filled
     * @return {@code true} if a valid full arrangement is found, {@code false} otherwise
     */
    private static boolean assembleTiles(List<Tile> tiles, Map<Long, Set<Long>> neighbors, Tile[][] assembledTiles, Set<Long> usedTileIds, int position) {
        int imageTileSize = assembledTiles.length;

        if (position == imageTileSize * imageTileSize) return true;

        int row = position / imageTileSize;
        int col = position % imageTileSize;

        Set<Long> candidateIds = candidateTileIds(neighbors, assembledTiles, row, col);

        for (Tile tile : tiles) {
            if (usedTileIds.contains(tile.id()) || !candidateIds.contains(tile.id())) continue;

            for (Tile orientedTile : tileOrientations(tile)) {
                if (!canPlaceTile(assembledTiles, orientedTile, row, col)) continue;

                assembledTiles[row][col] = orientedTile;
                usedTileIds.add(tile.id());

                if (assembleTiles(tiles, neighbors, assembledTiles, usedTileIds, position + 1)) return true;

                usedTileIds.remove(tile.id());
                assembledTiles[row][col] = null;
            }
        }

        return false;
    }

    /**
     * Determines candidate tile IDs for a given grid cell based on intersection of placed neighbour adjacency sets.
     *
     * @param neighbors the tile adjacency map
     * @param assembledTiles the currently assembled tile grid
     * @param row the row index of the target cell
     * @param col the column index of the target cell
     * @return the set of candidate tile IDs compatible with surrounding placed tiles
     */
    private static Set<Long> candidateTileIds(Map<Long, Set<Long>> neighbors, Tile[][] assembledTiles, int row, int col) {
        Set<Long> candidateIds = new HashSet<>();

        if (row > 0)
            candidateIds.addAll(neighbors.get(assembledTiles[row - 1][col].id()));

        if (col > 0) {
            Set<Long> leftNeighbors = neighbors.get(assembledTiles[row][col - 1].id());

            if (candidateIds.isEmpty()) candidateIds.addAll(leftNeighbors);
            else candidateIds.retainAll(leftNeighbors);
        }

        return candidateIds;
    }

    /**
     * Verifies if an oriented tile matches the boundary edges of already placed adjacent tiles above and to the left.
     *
     * @param assembledTiles the grid of currently placed tiles
     * @param tile the candidate oriented tile to check
     * @param row the target row index
     * @param col the target column index
     * @return {@code true} if the tile's edges align with adjacent placed tiles, {@code false} otherwise
     */
    private static boolean canPlaceTile(Tile[][] assembledTiles, Tile tile, int row, int col) {
        if (row > 0) {
            char[][] above = assembledTiles[row - 1][col].grid();
            if (!Arrays.equals(above[above.length - 1], tile.grid()[0])) return false;
        }

        if (col > 0) {
            char[][] left = assembledTiles[row][col - 1].grid();
            for (int r = 0; r < tile.grid().length; r++) {
                if (left[r][left[r].length - 1] != tile.grid()[r][0]) return false;
            }
        }

        return true;
    }

    /**
     * Generates all 8 unique rotation and horizontal reflection orientations of a 2D character grid.
     *
     * @param grid the initial 2D character grid
     * @return a list of 8 grid orientations (4 rotations unflipped and 4 rotations flipped)
     */
    private static List<char[][]> orientations(char[][] grid) {
        List<char[][]> results = new ArrayList<>();
        char[][] current = grid;

        for (int flip = 0; flip < 2; flip++) {
            for (int rot = 0; rot < 4; rot++) {
                results.add(current);
                current = rotateClockwise(current);
            }
            current = flipHorizontal(grid);
        }

        return results;
    }

    /**
     * Generates all 8 orientations of a given tile, preserving its tile ID.
     *
     * @param tile the tile to orient
     * @return a list of 8 oriented {@link Tile} instances
     */
    private static List<Tile> tileOrientations(Tile tile) {
        return orientations(tile.grid()).stream().map(g -> new Tile(tile.id(), g)).toList();
    }

    /**
     * Rotates a square 2D character grid 90 degrees clockwise.
     *
     * @param grid the 2D character grid to rotate
     * @return the rotated character grid
     */
    private static char[][] rotateClockwise(char[][] grid) {
        int size = grid.length;
        char[][] rotated = new char[size][size];

        for (int row = 0; row < size; row++) {
            for (int col = 0; col < size; col++) {
                rotated[col][size - 1 - row] = grid[row][col];
            }
        }

        return rotated;
    }

    /**
     * Flips a square 2D character grid horizontally along its vertical axis.
     *
     * @param grid the 2D character grid to flip
     * @return the horizontally flipped character grid
     */
    private static char[][] flipHorizontal(char[][] grid) {
        int size = grid.length;
        char[][] flipped = new char[size][size];

        for (int row = 0; row < size; row++) {
            for (int col = 0; col < size; col++) {
                flipped[row][size - 1 - col] = grid[row][col];
            }
        }

        return flipped;
    }

    /**
     * Constructs a unified image grid from the assembled tiles by stripping the outer 1-pixel border of each tile.
     *
     * @param assembledTiles the 2D grid of placed and oriented tiles
     * @return the composite character image without internal tile borders
     */
    private static char[][] buildImageWithoutBorders(Tile[][] assembledTiles) {
        int tileGridSize = assembledTiles.length;
        int tileInnerSize = assembledTiles[0][0].grid().length - 2;
        int imageSize = tileGridSize * tileInnerSize;
        char[][] image = new char[imageSize][imageSize];

        for (int tileRow = 0; tileRow < tileGridSize; tileRow++) {
            for (int tileCol = 0; tileCol < tileGridSize; tileCol++) {
                char[][] tileGrid = assembledTiles[tileRow][tileCol].grid();

                for (int row = 1; row < tileGrid.length - 1; row++) {
                    for (int col = 1; col < tileGrid[row].length - 1; col++) {
                        int imageRow = tileRow * tileInnerSize + row - 1;
                        int imageCol = tileCol * tileInnerSize + col - 1;

                        image[imageRow][imageCol] = tileGrid[row][col];
                    }
                }
            }
        }

        return image;
    }

    /**
     * Counts the total number of sea monster patterns detected in the provided image orientation.
     *
     * @param image the 2D character image grid
     * @return the number of sea monsters found
     */
    private static int countSeaMonsters(char[][] image) {
        int monsters = 0;
        int height = MONSTER_PATTERN.length;
        int width = MONSTER_PATTERN[0].length();

        for (int row = 0; row <= image.length - height; row++) {
            for (int col = 0; col <= image[row].length - width; col++) {
                if (isSeaMonsterAt(image, row, col)) monsters++;
            }
        }

        return monsters;
    }

    /**
     * Checks if a sea monster pattern matches the image starting at the specified top-left coordinate.
     *
     * @param image the 2D character image grid
     * @param startRow the starting row index
     * @param startCol the starting column index
     * @return {@code true} if every '#' character of the sea monster is present in the image, {@code false} otherwise
     */
    private static boolean isSeaMonsterAt(char[][] image, int startRow, int startCol) {
        for (int row = 0; row < MONSTER_PATTERN.length; row++) {
            for (int col = 0; col < MONSTER_PATTERN[row].length(); col++) {
                if (MONSTER_PATTERN[row].charAt(col) == '#' && image[startRow + row][startCol + col] != '#') {
                    return false;
                }
            }
        }

        return true;
    }

    /**
     * Counts the total number of '#' hash characters composing a single sea monster pattern.
     *
     * @return the number of '#' characters in the monster pattern
     */
    private static int seaMonsterHashes() {
        int count = 0;

        for (String row : MONSTER_PATTERN) {
            for (char c : row.toCharArray()) {
                if (c == '#') count++;
            }
        }

        return count;
    }

    /**
     * Counts the total number of '#' hash characters in the entire image.
     *
     * @param image the 2D character image grid
     * @return the count of '#' characters
     */
    private static long countHashes(char[][] image) {
        return Arrays.stream(image).flatMapToInt(row -> new String(row).chars()).filter(c -> c == '#').count();
    }

    /**
     * Solves Part One by finding all four corner tiles (tiles with exactly two neighbours) and calculating their ID product.
     *
     * @param neighbors the tile adjacency map
     * @return the product of the four corner tile IDs
     */
    private static long solvePartOne(Map<Long, Set<Long>> neighbors) {
        return neighbors.entrySet().stream()
                .filter(e -> e.getValue().size() == 2)
                .mapToLong(Map.Entry::getKey)
                .reduce(1, (a, b) -> a * b);
    }

    /**
     * Solves Part Two by assembling the tiles, stripping borders, finding sea monsters, and calculating water roughness.
     *
     * @param tiles the list of parsed tiles
     * @param neighbors the tile adjacency map
     * @return the count of '#' habitat tiles not part of any sea monster
     */
    private static long solvePartTwo(List<Tile> tiles, Map<Long, Set<Long>> neighbors) {
        int imageTileSize = (int) Math.sqrt(tiles.size());
        Tile[][] assembledTiles = new Tile[imageTileSize][imageTileSize];

        Tile corner = tiles.stream().filter(tile -> neighbors.get(tile.id()).size() == 2).findFirst().orElseThrow();

        for (Tile orientedCorner : tileOrientations(corner)) {
            assembledTiles[0][0] = orientedCorner;
            Set<Long> usedTileIds = new HashSet<>();
            usedTileIds.add(corner.id());

            if (assembleTiles(tiles, neighbors, assembledTiles, usedTileIds, 1)) {
                char[][] image = buildImageWithoutBorders(assembledTiles);

                for (char[][] orientedImage : orientations(image)) {
                    int seaMonsters = countSeaMonsters(orientedImage);

                    if (seaMonsters > 0) return countHashes(orientedImage) - (long) seaMonsters * seaMonsterHashes();
                }
            }

            usedTileIds.remove(corner.id());
            assembledTiles[0][0] = null;
        }

        throw new IllegalStateException("Could not solve part two");
    }

    public static void run() {
        String input = Utils.getInputData(20);
        List<Tile> tiles = parseTiles(input);
        Map<Long, Set<Long>> neighbors = buildNeighborMap(tiles);

        LOGGER.info(() -> "Part One: " + solvePartOne(neighbors));
        LOGGER.info(() -> "Part Two: " + solvePartTwo(tiles, neighbors));
    }
}
