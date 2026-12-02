# Advent of Code 2026

<img src="https://img.shields.io/badge/-C%2B%2B-00599C?style=for-the-badge&labelColor=2b2b2b&logo=cplusplus&logoColor=white" alt="C++"> <img src="https://img.shields.io/badge/⭐-4%2F24%20-409900?style=for-the-badge&labelColor=2b2b2b" alt="Stars">

### Day 01 – Dusty Shed

#### Part 1
- **Requirement:** Find the three most common distinct IDs and multiply them together.
- **Technique:** Parse the IDs, count occurrences with a hash map, and sort by frequency descending, preferring smaller IDs on ties.

#### Part 2
- **Requirement:** Find the three least common distinct IDs and multiply them together.
- **Technique:** Count occurrences with a hash map and sort by frequency ascending, preferring smaller IDs on ties.

---

### Day 02 - Fulminating Farmland

#### Part 1
- **Requirement:** Starting at `r`, follow the instructions forward through the repeating `roygbv` waypoints and calculate the total distance. An instruction for the current waypoint requires a full six moves.
- **Technique:** Track the current waypoint and use modular arithmetic to calculate the forward distance for each instruction, ignoring line endings.

#### Part 2
- **Requirement:** Rearrange the instructions to maximize the total distance traveled.
- **Technique:** An optimal order visits waypoint groups in reverse cycle order. Instead of rearranging them, start with six moves per instruction and subtract the greatest reverse-cycle distance from `r` to any required waypoint.

---