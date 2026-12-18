package aoc2020;

import java.util.ArrayDeque;
import java.util.HashSet;
import java.util.Queue;
import java.util.Set;
import java.util.logging.Logger;
import java.util.stream.Collectors;

/**
 * Day 22: Crab Combat.
 * <p>
 * Simulates card games of Combat against the small crab.
 * Part one simulates standard Combat with higher-card-wins rules until one player holds all cards.
 * Part two simulates Recursive Combat with recursive sub-games and infinite game cycle prevention.
 */
public class Day22 {
    private Day22() {/* This utility class should not be instantiated */}

    private static final Logger LOGGER = Logger.getLogger(Day22.class.getName());

    /**
     * Parses a player's starting card deck block from the puzzle input.
     *
     * @param block the string block containing the player's card list
     * @return a {@link Queue} containing the cards in top-to-bottom order
     */
    private static Queue<Integer> parseDeck(String block) {
        return block.lines().skip(1).map(String::strip).filter(s -> !s.isEmpty()).map(Integer::parseInt).collect(Collectors.toCollection(ArrayDeque::new));
    }

    /**
     * Calculates the final winning score for a deck of cards.
     *
     * @param deck the winning player's deck
     * @return the calculated score multiplying each card value by its reverse position
     */
    private static int calculateScore(Queue<Integer> deck) {
        int score = 0;
        int multiplier = deck.size();
        while (!deck.isEmpty()) {
            score += deck.poll() * multiplier--;
        }
        return score;
    }

    /**
     * Recursively plays a game of Recursive Combat between two players.
     *
     * @param player1 the current deck for player 1
     * @param player2 the current deck for player 2
     * @return {@code true} if player 1 wins the game, or {@code false} if player 2 wins
     */
    private static boolean playRecursiveCombat(Queue<Integer> player1, Queue<Integer> player2) {
        Set<String> seen = new HashSet<>();

        while (!player1.isEmpty() && !player2.isEmpty()) {
            String state = player1 + "|" + player2;
            if (!seen.add(state)) {
                return true;
            }

            int card1 = player1.poll();
            int card2 = player2.poll();

            boolean player1WinsRound;
            if (player1.size() >= card1 && player2.size() >= card2) {
                Queue<Integer> subDeck1 = player1.stream().limit(card1).collect(Collectors.toCollection(ArrayDeque::new));
                Queue<Integer> subDeck2 = player2.stream().limit(card2).collect(Collectors.toCollection(ArrayDeque::new));
                player1WinsRound = playRecursiveCombat(subDeck1, subDeck2);
            } else {
                player1WinsRound = card1 > card2;
            }

            if (player1WinsRound) {
                player1.add(card1);
                player1.add(card2);
            } else {
                player2.add(card2);
                player2.add(card1);
            }
        }

        return !player1.isEmpty();
    }

    /**
     * Solves Part One by simulating standard Combat until one player has all cards.
     *
     * @param player1 the starting deck for player 1
     * @param player2 the starting deck for player 2
     * @return the winning player's score
     */
    public static int solvePartOne(Queue<Integer> player1, Queue<Integer> player2) {
        while (!player1.isEmpty() && !player2.isEmpty()) {
            int card1 = player1.poll();
            int card2 = player2.poll();

            if (card1 > card2) {
                player1.add(card1);
                player1.add(card2);
            } else {
                player2.add(card2);
                player2.add(card1);
            }
        }

        Queue<Integer> winner = player1.isEmpty() ? player2 : player1;
        return calculateScore(winner);
    }

    /**
     * Solves Part Two by simulating Recursive Combat and calculating the winner's score.
     *
     * @param player1 the starting deck for player 1
     * @param player2 the starting deck for player 2
     * @return the winning player's score
     */
    public static int solvePartTwo(Queue<Integer> player1, Queue<Integer> player2) {
        boolean player1Won = playRecursiveCombat(player1, player2);
        Queue<Integer> winningDeck = player1Won ? player1 : player2;
        return calculateScore(winningDeck);
    }

    public static void run() {
        String input = Utils.getInputData(22);
        String[] blocks = input.strip().split("\\R\\R");

        Queue<Integer> player1 = parseDeck(blocks[0]);
        Queue<Integer> player2 = parseDeck(blocks[1]);

        LOGGER.info(() -> "Part One: " + solvePartOne(new ArrayDeque<>(player1), new ArrayDeque<>(player2)));
        LOGGER.info(() -> "Part Two: " + solvePartTwo(new ArrayDeque<>(player1), new ArrayDeque<>(player2)));
    }
}
