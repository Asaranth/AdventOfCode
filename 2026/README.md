# Advent of Code 2026

<img src="https://img.shields.io/badge/-C++-f34b7d?style=for-the-badge&labelColor=2b2b2b&logo=cplusplus&logoColor=white" alt="C++"> <img src="https://img.shields.io/badge/⭐-14%2F24%20-409900?style=for-the-badge&labelColor=2b2b2b" alt="Stars">

### Day 01 – Dusty Shed

#### Part 1

- **Requirement:** Find the three most common distinct IDs and multiply them together.
- **Technique:** Parse the IDs, count occurrences with a hash map, and sort by frequency descending, preferring smaller
  IDs on ties.

#### Part 2

- **Requirement:** Find the three least common distinct IDs and multiply them together.
- **Technique:** Count occurrences with a hash map and sort by frequency ascending, preferring smaller IDs on ties.

---

### Day 02 - Fulminating Farmland

#### Part 1

- **Requirement:** Starting at `r`, follow the instructions forward through the repeating `roygbv` waypoints and
  calculate the total distance. An instruction for the current waypoint requires a full six moves.
- **Technique:** Track the current waypoint and use modular arithmetic to calculate the forward distance for each
  instruction, ignoring line endings.

#### Part 2

- **Requirement:** Rearrange the instructions to maximize the total distance travelled.
- **Technique:** An optimal order visits waypoint groups in reverse cycle order. Instead of rearranging them, start with
  six moves per instruction and subtract the greatest reverse-cycle distance from `r` to any required waypoint.

---

### Day 03 - Foggy Forest

#### Part 1

- **Requirement:** Count grid-aligned squares with trees at all four corners.
- **Technique:** For each tree, try each possible side length and check the other three corners.

#### Part 2

- **Requirement:** Count squares with trees at all four corners, including rotated squares.
- **Technique:** From each topmost tree, try side offsets and their perpendicular offsets, checking the other three
  corners once per square.

---

### Day 04 - Perilous Pier

#### Part 1

- **Requirement:** Sum the fewest repeating printer instructions needed to reproduce each damaged barcode, allowing any
  colour for unknown positions.
- **Technique:** Try instruction lengths in ascending order, ensuring all known colours at each position modulo the
  length agree.

#### Part 2

- **Requirement:** Remove the line breaks and find the fewest instructions for the single damaged barcode.
- **Technique:** Concatenate the lines and apply the same modulo-based compatibility check to the complete barcode.

---

### Day 05 - Rhythmic Factory

#### Part 1

- **Requirement:** Sum each distinct value reachable from zero with at most three button presses.
- **Technique:** Simulate every button from each newly reached value for three rounds, using a set to count each value
  once.

#### Part 2

- **Requirement:** Sum each distinct value reachable with any number of button presses on a four-digit screen.
- **Technique:** Explore reachable values until no new ones remain, ignoring button results above 9999.

---

### Day 06 - Obscure Airfield

#### Part 1

- **Requirement:** Find the middle light in an odd-sized rectangular grid from its orthogonal connections.
- **Technique:** Parse each light's neighbours into bidirectional connections, then use breadth-first search to measure distances from a
  corner and its nearest adjacent corner.
  Derive each light's column from the difference between those distances and its row from its distance to the first
  corner. For a single-row grid, use the distance from an endpoint directly. Select the middle light from the reconstructed grid.

#### Part 2

- **Requirement:** Find the coordinates of light 2026 using the known positions of lights 1, 2 and 3.
- **Technique:** Reuse the reconstructed grid and try rotations and reflections, translating each to match light 1;
  check lights 2 and 3, then transform light 2026's coordinates.

---

### Day 07 - Lava Flows

#### Part 1

- **Requirement:** Find the coordinates of the shovel from the location instructions.
- **Technique:** Parse absolute coordinates, offsets and midpoint relationships, then repeatedly resolve locations from
  known coordinates, including by reversing offsets and midpoint relationships.

#### Part 2

- **Requirement:** Find the coordinates of `X` using the same location instructions.
- **Technique:** Resolve what can be found directly, then express the remaining relationships as equations and eliminate
  unknown locations until `X` can be determined. Locations with the same midpoint endpoints are treated as equivalent.
