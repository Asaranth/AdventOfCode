package aoc2020;

import java.util.Arrays;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.logging.Logger;
import java.util.stream.Collectors;

/**
 * Day 21: Allergen Assessment.
 * <p>
 * Determines which ingredients contain specific allergens by intersecting candidate ingredient sets for each allergen.
 * Part one identifies ingredients that cannot possibly contain any allergen and counts their total occurrences in all recipes.
 * Part two iteratively resolves 1-to-1 allergen-ingredient mappings and formats the canonical dangerous ingredient list sorted alphabetically by allergen.
 */
public class Day21 {
    private Day21() {/* This utility class should not be instantiated */}

    private static final Logger LOGGER = Logger.getLogger(Day21.class.getName());

    /**
     * Represents a food item consisting of a set of ingredient names and declared allergen labels.
     *
     * @param ingredients the set of ingredients in this food item
     * @param allergens the set of allergens known to be contained in this food item
     */
    record Food(Set<String> ingredients, Set<String> allergens) {}

    /**
     * Parses a line of puzzle input into a {@link Food} record containing ingredients and listed allergens.
     *
     * @param line the input line representing a single food recipe
     * @return the parsed {@link Food} instance
     */
    private static Food parseFood(String line) {
        String[] parts = line.split(" \\(contains ");
        Set<String> ingredients = Arrays.stream(parts[0].split(" ")).collect(Collectors.toSet());
        Set<String> allergens = Arrays.stream(parts[1].substring(0, parts[1].length() - 1).split(", ")).collect(Collectors.toSet());
        return new Food(ingredients, allergens);
    }

    /**
     * Maps each allergen to the intersection of ingredients appearing across all recipes that list that allergen.
     *
     * @param foods the list of parsed food items
     * @return a map from each allergen name to the set of candidate ingredients that could contain it
     */
    private static Map<String, Set<String>> getPossibleIngredientsByAllergen(List<Food> foods) {
        Map<String, Set<String>> possibleIngredientsByAllergen = new HashMap<>();

        for (Food food : foods) {
            for (String allergen : food.allergens()) {
                possibleIngredientsByAllergen.merge(allergen, new HashSet<>(food.ingredients()), (existingIngredients, currentIngredients) -> {
                    existingIngredients.retainAll(currentIngredients);
                    return existingIngredients;
                });
            }
        }

        return possibleIngredientsByAllergen;
    }

    /**
     * Solves Part One by counting the total appearances of ingredients that cannot contain any allergen.
     *
     * @param foods the list of all food items
     * @param possibleIngredientsByAllergen the map of possible candidate ingredients per allergen
     * @return the total number of times safe ingredients appear across all food items
     */
    private static int solvePartOne(List<Food> foods, Map<String, Set<String>> possibleIngredientsByAllergen) {
        Set<String> ingredientsThatCouldContainAllergens = possibleIngredientsByAllergen.values().stream().flatMap(Set::stream).collect(Collectors.toSet());

        int safeIngredientsAppearance = 0;

        for (Food food : foods) {
            for (String ingredients : food.ingredients()) {
                if (!ingredientsThatCouldContainAllergens.contains(ingredients)) safeIngredientsAppearance++;
            }
        }

        return safeIngredientsAppearance;
    }

    /**
     * Solves Part Two by iteratively resolving unique allergen-to-ingredient assignments and sorting them alphabetically by allergen.
     *
     * @param possibleIngredientsByAllergen the map of candidate ingredients for each allergen
     * @return a comma-separated string of dangerous ingredients sorted alphabetically by allergen name
     */
    private static String solvePartTwo(Map<String, Set<String>> possibleIngredientsByAllergen) {
        Map<String, String> ingredientByAllergen = new HashMap<>();

        while (ingredientByAllergen.size() < possibleIngredientsByAllergen.size()) {
            for (Map.Entry<String, Set<String>> entry : possibleIngredientsByAllergen.entrySet()) {
                Set<String> possibleIngredients = entry.getValue();

                possibleIngredients.removeAll(ingredientByAllergen.values());

                if (possibleIngredients.size() == 1)
                    ingredientByAllergen.put(entry.getKey(), possibleIngredients.iterator().next());

            }
        }

        return ingredientByAllergen.entrySet().stream().sorted(Map.Entry.comparingByKey()).map(Map.Entry::getValue).collect(Collectors.joining(","));
    }

    public static void run() {
        String input = Utils.getInputData(21);
        List<Food> foods = input.lines().filter(line -> !line.isBlank()).map(Day21::parseFood).toList();
        Map<String, Set<String>> possibleIngredientsByAllergen = getPossibleIngredientsByAllergen(foods);

        LOGGER.info(() -> "Part One: " + solvePartOne(foods, possibleIngredientsByAllergen));
        LOGGER.info(() -> "Part Two: " + solvePartTwo(possibleIngredientsByAllergen));
    }
}
