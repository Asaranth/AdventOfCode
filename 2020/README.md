# Advent of Code 2020

<img src="https://img.shields.io/badge/-Java-ED8B00?style=for-the-badge&labelColor=2b2b2b&logo=openjdk" alt="Java"> <img src="https://img.shields.io/badge/⭐-50%2F50%20-409900?style=for-the-badge&labelColor=2b2b2b" alt="Stars">

### Day 01 – Report Repair
#### Part 1
- **Requirement:** Find two numbers in the input that sum to 2020; return their product.
- **Technique:** Recursive combination search with target reduction.

#### Part 2
- **Requirement:** Find three numbers in the input that sum to 2020; return their product.
- **Technique:** Recursive combination search with target reduction.

---

### Day 02 – Password Philosophy
#### Part 1
- **Requirement:** Count passwords where the given letter appears at least the minimum number of times and at most the maximum number of times.
- **Technique:** Parse policy records, count character occurrences with streams, and filter by inclusive min/max bounds.

#### Part 2
- **Requirement:** Count passwords where the given letter appears in exactly one of the two specified positions.
- **Technique:** Treat policy numbers as one-based positions, check both indexed characters, and use XOR logic to require exactly one match.

---

### Day 03 – Toboggan Trajectory
#### Part 1
- **Requirement:** Count trees encountered starting at top-left and following a slope of right 3, down 1 across a horizontally repeating map until reaching the bottom.
- **Technique:** 2D grid traversal using modular arithmetic for horizontal pattern repetition (`col % width`).

#### Part 2
- **Requirement:** Count trees encountered across five different slopes and find the product of all counts.
- **Technique:** Generalised slope traversal helper parameterised by `(right, down)` and 64-bit product reduction.

---

### Day 04 – Passport Processing
#### Part 1
- **Requirement:** Count passports that contain all required fields (`byr`, `iyr`, `eyr`, `hgt`, `hcl`, `ecl`, `pid`; `cid` is optional).
- **Technique:** Parse blank-line-separated passport records into key-value maps and filter for the presence of all required fields.

#### Part 2
- **Requirement:** Count passports where all required fields are present and satisfy specific format and range validation rules.
- **Technique:** Strict data validation using regular expressions and bounded range checks for each field.

---

### Day 05 – Binary Boarding
#### Part 1
- **Requirement:** Find the highest seat ID on a boarding pass.
- **Technique:** Decode binary space partitioning instructions (`F`/`B` for 7-bit row, `L`/`R` for 3-bit column) to calculate seat ID (`row * 8 + column`) and find the maximum ID.

#### Part 2
- **Requirement:** Find the missing seat ID whose neighbouring seat IDs (`ID - 1` and `ID + 1`) are present.
- **Technique:** Collect all seat IDs in a set, determine the min and max seat IDs, and identify the missing ID with both adjacent neighbours present.

---

### Day 06 – Custom Customs
#### Part 1
- **Requirement:** Count the number of questions to which anyone in each group answered "yes" and return the sum across all groups.
- **Technique:** Concatenate each group's passenger answer strings, extract distinct character counts using streams, and sum totals across groups.

#### Part 2
- **Requirement:** Count the number of questions to which everyone in each group answered "yes" and return the sum across all groups.
- **Technique:** Filter unique characters from the first person's answers where every person in the group answered "yes", and sum counts across groups.

---

### Day 07 – Handy Haversacks
#### Part 1
- **Requirement:** Count how many bag colours can eventually contain at least one `shiny gold` bag.
- **Technique:** Build an inverted containment map (reverse adjacency graph) and traverse it using breadth-first search (BFS) to find all unique ancestor bag colours.

#### Part 2
- **Requirement:** Count the total number of individual bags required inside a single `shiny gold` bag.
- **Technique:** Recursive depth-first traversal of the bag containment graph to calculate the cumulative sum and product of all nested bags.

---

### Day 08 – Handheld Halting
#### Part 1
- **Requirement:** Simulate the boot code instructions until an instruction is about to execute a second time; return the accumulator value.
- **Technique:** State machine simulation with a visited instruction set (`HashSet`) to detect infinite loops.

#### Part 2
- **Requirement:** Fix the boot program by changing exactly one `jmp` to `nop` (or `nop` to `jmp`) so it terminates normally; return the accumulator value after termination.
- **Technique:** Iterative single-instruction mutation testing (`nop` ↔ `jmp`) and state machine simulation until reaching normal termination.

---

### Day 09 – Encoding Error
#### Part 1
- **Requirement:** Find the first number in the sequence (after the 25-number preamble) that is not the sum of two of the previous 25 numbers.
- **Technique:** Sliding window pair sum validation across the preceding 25-number preamble.

#### Part 2
- **Requirement:** Find a contiguous range of at least two numbers that sum to the invalid number from Part 1; return the sum of the smallest and largest numbers in that range.
- **Technique:** Two-pointer sliding window range search and min/max reduction.

---

### Day 10 – Adapter Array
#### Part 1
- **Requirement:** Connect all adapters from the 0-jolt outlet to your device; return the product of the number of 1-jolt differences and 3-jolt differences.
- **Technique:** Array sorting and linear traversal tracking 1-jolt and 3-jolt step differences.

#### Part 2
- **Requirement:** Calculate the total number of distinct valid arrangements of adapters that can connect the charging outlet to your device.
- **Technique:** Dynamic programming (1D tabulation) over the sorted adapter sequence summing reachable predecessor paths within a 3-jolt window.

---

### Day 11 – Seating System
#### Part 1
- **Requirement:** Simulate the seating cellular automaton based on adjacent seats until equilibrium; return the total number of occupied seats.
- **Technique:** 2D grid cellular automaton simulation checking eight adjacent neighbours with an occupancy threshold of 4 until equilibrium.

#### Part 2
- **Requirement:** Simulate the seating automaton based on the first visible seat in each of the eight directions with an occupancy threshold of 5; return the total number of occupied seats.
- **Technique:** 2D grid cellular automaton simulation using ray casting in eight directions to find the first visible seats with an occupancy threshold of 5 until equilibrium.

---

### Day 12 – Rain Risk
#### Part 1
- **Requirement:** Follow the navigation instructions to move and turn the ship; return the Manhattan distance from the starting position.
- **Technique:** Direct 2D vector translation and modular arithmetic turn angle mapping (`Math.floorMod`) to track ship position and facing direction, followed by Manhattan distance calculation.

#### Part 2
- **Requirement:** Follow the navigation instructions to move and rotate the waypoint and move the ship toward it; return the Manhattan distance from the starting position.
- **Technique:** Relative waypoint vector translation and 90-degree quadrant rotation around the origin with scalar vector multiplication for ship translation, followed by Manhattan distance calculation.

---

### Day 13 – Shuttle Search
#### Part 1
- **Requirement:** Find the earliest bus you can take given your earliest departure time; return the bus ID multiplied by the minutes you need to wait.
- **Technique:** Filter active bus IDs, calculate the next departure timestamp for each bus using modular arithmetic, group departures in a sorted map (`TreeMap`), and select the earliest bus departure.

#### Part 2
- **Requirement:** Find the earliest timestamp such that each bus departs at an offset matching its index position in the list.
- **Technique:** Chinese Remainder Theorem (CRT) sieve method / incremental step search by updating the step size with the product of coprime bus moduli as each congruence condition `(timestamp + offset) % bus_id == 0` is satisfied.

---

### Day 14 – Docking Data
#### Part 1
- **Requirement:** Execute the initialisation program where bitmasks modify the binary values written to memory addresses; return the sum of all values in memory.
- **Technique:** Parse 36-bit masks and memory assignments, apply bitwise OR (`|=`) for '1' bits and bitwise AND with inverted mask (`&= ~`) for '0' bits to modify values before storing in a memory map (`Map<Long, Long>`), and calculate the sum of remaining values.

#### Part 2
- **Requirement:** Execute the initialisation program where bitmasks apply to memory addresses with floating bits; return the sum of all values in memory.
- **Technique:** Memory address decoding / combinatorial bit generation by forcing '1' bits and identifying floating 'X' bit positions, expanding each address across all $2^N$ permutations using bit manipulation, and updating memory before summing values.

---

### Day 15 – Rambunctious Recitation
#### Part 1
- **Requirement:** Play the memory game starting with the input list; determine the 2020th number spoken.
- **Technique:** Simulate the memory game using a hash map (`Map<Integer, Integer>`) to record the most recent turn each number was spoken, calculating the difference between successive occurrences, or speaking 0 for newly encountered numbers up to turn 2020.

#### Part 2
- **Requirement:** Play the memory game starting with the input list; determine the 30000000th number spoken.
- **Technique:** Scale the same turn-tracking simulation and hash map history lookup to 30 million turns to find the 30,000,000th spoken number.

---

### Day 16 – Ticket Translation
#### Part 1
- **Requirement:** Identify all invalid field values across nearby tickets that do not match any field's valid ranges; return the sum of these invalid values (error rate).
- **Technique:** Parse ticket notes (dual-range field rules, your ticket, nearby tickets) and stream nearby ticket values to sum those that fail validation against every field rule.

#### Part 2
- **Requirement:** Discard invalid tickets, determine the correct field assignment for each index, and return the product of the six "departure" field values on your ticket.
- **Technique:** Filter valid tickets, identify valid rule candidate sets for each ticket field index, iteratively resolve unique 1-to-1 field assignments by constraint elimination, and multiply the values for all fields starting with "departure" on your ticket.

---

### Day 17 – Conway Cubes
#### Part 1
- **Requirement:** Simulate a 3D Conway's Game of Life on pocket dimension hypercubes for six cycles; return the total number of active cubes.
- **Technique:** Coordinate-based sparse set simulation in 3D: parse initial 2D active `#` cubes into 3D points, compute all 26 neighbour offsets, aggregate active neighbour counts in a frequency map (`Map<Point, Integer>`), and apply Conway's transition rules over six boot cycles.

#### Part 2
- **Requirement:** Simulate a 4D Conway's Game of Life (4D hypercubes) for six cycles; return the total number of active cubes.
- **Technique:** Generalise the N-dimensional coordinate model to 4D ($3^4–1 = 80$ neighbour offsets) using recursive offset generation, tracking sparse active hypercubes in `Set<Point>` across 6 boot cycles.

---

### Day 18 – Operation Order
#### Part 1
- **Requirement:** Evaluate math expressions where addition and multiplication have equal precedence and evaluate left-to-right; return the sum of all expression results.
- **Technique:** Precedence climbing expression parsing: assign equal precedence (`1`) to `+` and `*`, evaluate binary operators left-to-right, and recursively evaluate parenthesised sub-expressions.

#### Part 2
- **Requirement:** Evaluate math expressions where addition has higher precedence than multiplication; return the sum of all expression results.
- **Technique:** Custom operator precedence parsing: adjust precedence weights giving addition higher precedence (`2`) than multiplication (`1`) in the precedence climbing evaluator so additions bind tighter than multiplications.

---

### Day 19 – Monster Messages
#### Part 1
- **Requirement:** Determine how many received messages completely match rule `0` based on the rule definitions.
- **Technique:** Recursive regex expansion: translate acyclic grammar rules into nested non-capturing regex groups (`(?:...)`) with memoization, anchor with `^` and `$`, and match messages using regular expressions.

#### Part 2
- **Requirement:** Update rules `8` and `11` to be recursive (`8: 42 | 42 8` and `11: 42 31 | 42 11 31`); count how many messages match rule `0`.
- **Technique:** Memorised recursive descent parsing: evaluate grammar rule branches by tracking sets of valid intermediate character indices after each sub-rule match, caching `(ruleId, index)` states to handle recursive rules and verify if any parse path completely consumes the message.

---

### Day 20 – Jurassic Jigsaw
#### Part 1
- **Requirement:** Reassemble image tiles by matching edge patterns; find the four corner tiles and return the product of their IDs.
- **Technique:** Edge matching and neighbour adjacency mapping: extract perimeter edge strings (and their reversals) for each tile, count matching edges between all tile pairs, and identify the four corner tiles as those with exactly two matched neighbours to compute the product of their IDs.

#### Part 2
- **Requirement:** Reconstruct the complete image without tile borders, search for sea monster patterns across orientations, and count the remaining `#` habitats (water roughness).
- **Technique:** Backtracking grid assembly and 2D pattern matching: assemble oriented tiles using candidate neighbour sets and edge alignment, strip outer tile borders into a unified image grid, scan all 8 rotation/reflection orientations for the sea monster pattern template, and subtract monster `#` cells from total hashes to determine water roughness.

---

### Day 21 – Allergen Assessment
#### Part 1
- **Requirement:** Identify ingredients that cannot contain any listed allergens; return how many times those ingredients appear across all food items.
- **Technique:** Set intersection across food items: for each allergen, compute the intersection of ingredient sets from all foods listing that allergen to determine candidate ingredients, then count total appearances across all recipes of ingredients not present in any candidate set.

#### Part 2
- **Requirement:** Determine the exact ingredient containing each allergen, sort ingredients alphabetically by allergen name, and return them as a comma-separated list.
- **Technique:** Iterative constraint elimination: repeatedly identify allergens with exactly one candidate ingredient, assign the single match, and remove that ingredient from remaining candidate sets until all mappings are resolved, then sort alphabetically by allergen and format into a comma-separated string.

---

### Day 22 – Crab Combat
#### Part 1
- **Requirement:** Simulate the card game Combat between two players until one player wins; calculate the winning player's score.
- **Technique:** Queue-based card game simulation: model player decks using `Queue<Integer>` (`ArrayDeque`), compare top drawn cards in each round, enqueue winning and losing cards at the bottom of the winner's deck, and compute the final score by weighting cards from top to bottom.

#### Part 2
- **Requirement:** Simulate Recursive Combat with recursive sub-games and infinite game prevention rules; calculate the winning player's score.
- **Technique:** Recursive game simulation with cycle detection: record deck state configurations in a `Set<String>` per game to prevent infinite loops, trigger recursive sub-games with copied sub-decks when both players hold sufficient cards, and calculate the overall winner's score.

---

### Day 23 – Crab Cups
#### Part 1
- **Requirement:** Simulate 100 moves of the circular cup game with 9 cups; return the cup labels clockwise starting after cup 1.
- **Technique:** Circular successor array simulation: maintain an array `next[]` where `next[cup]` points to the clockwise neighbour cup, splice out 3 picked-up cups with $O(1)$ pointer reassignments, insert them after the destination cup, and collect labels following cup 1 after 100 moves.

#### Part 2
- **Requirement:** Simulate 10 million moves with one million cups; return the product of the two cup labels immediately clockwise of cup 1.
- **Technique:** Scaled circular list pointer manipulation: extend the initial cup sequence up to 1,000,000 cups, execute 10,000,000 moves using the $O(1)$ successor array updates, and compute the 64-bit product of the two labels following cup 1.

---

### Day 24 – Lobby Layout
#### Part 1
- **Requirement:** Follow hexagonal step directions from the origin to flip hexagonal floor tiles between white and black; return the number of black tiles.
- **Technique:** Coordinate-based hexagonal grid tracking: map directional steps (`e`, `w`, `ne`, `nw`, `se`, `sw`) using doubled coordinate vectors, parse path strings, and toggle coordinates in a `Set<Point>` to determine initial black tiles.

#### Part 2
- **Requirement:** Simulate 100 days of hexagonal cellular automaton state transitions; return the total number of black tiles.
- **Technique:** Hexagonal Game of Life cellular automaton simulation: compute adjacent neighbour counts across 6 hexagonal offsets using a frequency map (`Map<Point, Integer>`), apply black/white tile transition rules simultaneously over 100 iterations, and count remaining active black tiles.

---

### Day 25 – Combo Breaker
#### Solution
- **Requirement:** Determine the secret loop sizes for the card and door public keys using modular arithmetic and calculate the resulting encryption key.
- **Technique:** Discrete logarithm and modular exponentiation: iteratively transform the initial subject number 7 under modulo 20,201,227 to find the card's secret loop size, then transform the door's public key using that loop size to compute the shared encryption key.
