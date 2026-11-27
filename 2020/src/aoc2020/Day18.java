package aoc2020;

import java.util.Map;
import java.util.logging.Logger;

/**
 * Day 18: Operation Order.
 * <p>
 * Evaluates custom arithmetic expressions containing addition, multiplication, and parentheses using precedence climbing parsing.
 * Part one evaluates expressions where addition and multiplication have equal precedence (left-to-right).
 * Part two evaluates expressions where addition has higher precedence than multiplication (advanced math).
 */
public class Day18 {
    private Day18() {/* This utility class should not be instantiated */}

    private static final Logger LOGGER = Logger.getLogger(Day18.class.getName());

    /**
     * Represents the result of parsing a sub-expression, containing its evaluated value and the next character index.
     *
     * @param value the evaluated numerical value
     * @param nextIndex the index in the expression string following this parsed token or sub-expression
     */
    private record Result(long value, int nextIndex) {}

    /**
     * Parses and evaluates a mathematical expression starting at the given index using precedence climbing.
     * <p>
     * Recursively processes binary operators as long as their precedence meets or exceeds the specified minimum precedence.
     *
     * @param expression the arithmetic expression string without whitespace
     * @param startIndex the starting character index in the expression
     * @param minimumPrecedence the minimum operator precedence threshold required to continue parsing operators at the current level
     * @param precedence a map defining precedence levels for supported operators (e.g., '+' and '*')
     * @return the evaluated result and the next character index to parse
     */
    private static Result parseExpression(String expression, int startIndex, int minimumPrecedence, Map<Character, Integer> precedence) {
        Result left = parseValue(expression, startIndex, precedence);
        long value = left.value();
        int i = left.nextIndex();

        while (i < expression.length()) {
            char operator = expression.charAt(i);

            if (operator == ')') break;
            if (!precedence.containsKey(operator)) break;

            int operatorPrecedence = precedence.get(operator);
            if (operatorPrecedence < minimumPrecedence) break;

            Result right = parseExpression(expression, i + 1, operatorPrecedence + 1, precedence);

            if (operator == '+') value += right.value();
            else if (operator == '*') value *= right.value();

            i = right.nextIndex();
        }

        return new Result(value, i);
    }

    /**
     * Parses a primary value from the expression, which is either a single-digit integer or a parenthesised sub-expression.
     *
     * @param expression the arithmetic expression string without whitespace
     * @param startIndex the starting character index in the expression
     * @param precedence a map defining precedence levels for supported operators
     * @return the evaluated value of the primary token and the next character index
     */
    private static Result parseValue(String expression, int startIndex, Map<Character, Integer> precedence) {
        char c = expression.charAt(startIndex);

        if (Character.isDigit(c)) return new Result(Character.getNumericValue(c), startIndex + 1);

        Result inner = parseExpression(expression, startIndex + 1, 0, precedence);
        return new Result(inner.value(), inner.nextIndex() + 1);
    }

    /**
     * Evaluates all expressions under the given operator precedence rules and computes their sum.
     *
     * @param expressions the array of arithmetic expression strings
     * @param precedence a map defining precedence levels for supported operators ('+' and '*')
     * @return the total sum of evaluated results across all expressions
     */
    private static long solve(String[] expressions, Map<Character, Integer> precedence) {
        long result = 0;

        for (String expression : expressions)
            result += parseExpression(expression, 0, 0, precedence).value();

        return result;
    }

    public static void run() {
        String input = Utils.getInputData(18);
        String[] expressions = input.replace(" ", "").lines().toArray(String[]::new);

        LOGGER.info(() -> "Part One: " + solve(expressions, Map.of('+', 1, '*', 1)));
        LOGGER.info(() -> "Part Two: " + solve(expressions, Map.of('+', 2, '*', 1)));
    }
}