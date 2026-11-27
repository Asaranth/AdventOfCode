package aoc2020;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.logging.Logger;
import java.util.regex.Pattern;

/**
 * Day 19: Monster Messages.
 * <p>
 * Validates transmitted messages against formal grammar rules.
 * Part one translates non-recursive rule definitions into a regular expression to validate messages against rule 0.
 * Part two accommodates recursive grammar rules by evaluating valid string partition indices via memorised recursive descent parsing.
 */
public class Day19 {
    private Day19() {/* This utility class should not be instantiated */}

    private static final Logger LOGGER = Logger.getLogger(Day19.class.getName());

    /**
     * Recursively builds a regular expression string for a grammar rule with memoization.
     * <p>
     * Expands rule references into nested non-capturing groups {@code (?:...)} and resolves literal character terminals.
     *
     * @param ruleId the identifier of the rule to convert
     * @param rules the map of all rule definitions indexed by rule ID
     * @param cache the memoization map storing compiled regex strings for visited rules
     * @return the regular expression string matching the specified rule
     */
    private static String buildRegex(String ruleId, Map<String, String> rules, Map<String, String> cache) {
        if (cache.containsKey(ruleId)) return cache.get(ruleId);

        String rule = rules.get(ruleId);
        if (rule == null) throw new IllegalArgumentException("Missing rule: " + ruleId + ". Found rules: " + rules.keySet());

        String regex;

        if (rule.contains("\"")) {
            regex = rule.replace("\"", "").trim();
        } else {
            StringBuilder builder = new StringBuilder("(?:");

            for (String token : rule.trim().split("\\s+")) {
                if ("|".equals(token)) builder.append('|');
                else builder.append(buildRegex(token, rules, cache));
            }

            builder.append(')');
            regex = builder.toString();
        }

        cache.put(ruleId, regex);
        return regex;
    }

    /**
     * Matches a message against a grammar rule starting from a specific character index using branch parsing and memoization.
     * <p>
     * Tracks all possible end indices that satisfy the rule definition, supporting recursive rules and branch alternatives.
     *
     * @param ruleId the identifier of the rule to evaluate
     * @param index the starting character index in the message
     * @param message the message string being validated
     * @param rules the map of all rule definitions
     * @param cache the memoization cache mapping {@code "ruleId:index"} to the set of valid next character indices
     * @return the set of character indices immediately following all valid rule matches
     */
    private static Set<Integer> matchRule(String ruleId, int index, String message, Map<String, String> rules, Map<String, Set<Integer>> cache) {
        String cacheKey = ruleId + ":" + index;
        if (cache.containsKey(cacheKey)) return cache.get(cacheKey);

        Set<Integer> matches = new HashSet<>();

        if (index >= message.length()) {
            cache.put(cacheKey, matches);
            return matches;
        }

        String rule = rules.get(ruleId);
        if (rule == null) throw new IllegalArgumentException("Missing rule: " + ruleId + ". Found rules: " + rules.keySet());

        if (rule.contains("\"")) {
            char expected = rule.replace("\"", "").trim().charAt(0);

            if (message.charAt(index) == expected) matches.add(index + 1);
        } else {
            for (String option : rule.split("\\|")) {
                Set<Integer> positions = new HashSet<>();
                positions.add(index);

                for (String token : option.trim().split("\\s+")) {
                    Set<Integer> nextPositions = new HashSet<>();

                    for (int position : positions)
                        nextPositions.addAll(matchRule(token, position, message, rules, cache));

                    positions = nextPositions;

                    if (positions.isEmpty()) break;
                }

                matches.addAll(positions);
            }
        }

        cache.put(cacheKey, matches);
        return matches;
    }

    /**
     * Determines whether the given message completely matches rule 0.
     *
     * @param message the message string to test
     * @param rules the map of grammar rule definitions
     * @return {@code true} if at least one valid parse path consumes the entire message, {@code false} otherwise
     */
    private static boolean matchesRuleZero(String message, Map<String, String> rules) {
        return matchRule("0", 0, message, rules, new HashMap<>()).contains(message.length());
    }

    /**
     * Solves Part One by translating rule 0 into a compiled regex and counting fully matched messages.
     *
     * @param rules the map of non-recursive grammar rule definitions
     * @param messages the array of message strings to validate
     * @return the number of messages that completely match rule 0
     */
    private static int solvePartOne(Map<String, String> rules, String[] messages) {
        Pattern ruleZero = Pattern.compile("^" + buildRegex("0", rules, new HashMap<>()) + "$");

        int matches = 0;

        for (String message : messages)
            if (ruleZero.matcher(message).matches()) matches++;

        return matches;
    }

    /**
     * Solves Part Two by updating rules 8 and 11 with recursive alternatives and counting matching messages.
     *
     * @param rules the map of initial grammar rule definitions
     * @param messages the array of message strings to validate
     * @return the number of messages that completely match updated rule 0
     */
    private static int solvePartTwo(Map<String, String> rules, String[] messages) {
        Map<String, String> updatedRules = new HashMap<>(rules);
        updatedRules.put("8", "42 | 42 8");
        updatedRules.put("11", "42 31 | 42 11 31");

        int matches = 0;

        for (String message : messages)
            if (matchesRuleZero(message, updatedRules)) matches++;

        return matches;
    }

    public static void run() {
        String input = Utils.getInputData(19);

        Map<String, String> rules = new HashMap<>();
        List<String> messages = new ArrayList<>();

        boolean parsingMessages = false;

        for (String line : input.lines().toList()) {
            if (line.isBlank()) {
                parsingMessages = true;
                continue;
            }

            if (parsingMessages) {
                messages.add(line.trim());
            } else {
                String[] parts = line.split(":", 2);
                rules.put(parts[0].trim(), parts[1].trim());
            }
        }

        String[] messageArray = messages.toArray(String[]::new);

        LOGGER.info(() -> "Part One: " + solvePartOne(rules, messageArray));
        LOGGER.info(() -> "Part Two: " + solvePartTwo(rules, messageArray));
    }
}