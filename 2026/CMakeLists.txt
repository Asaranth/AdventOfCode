cmake_minimum_required(VERSION 4.4)
project(2026)

set(CMAKE_CXX_STANDARD 20)
set(CMAKE_CXX_STANDARD_REQUIRED ON)

add_executable(day01 01.cpp Utils.cpp)
add_executable(day02 02.cpp Utils.cpp)
add_executable(day03 03.cpp Utils.cpp)
add_executable(day04 04.cpp Utils.cpp)
add_executable(day05 05.cpp Utils.cpp)
add_executable(day06 06.cpp Utils.cpp)
add_executable(day07 07.cpp Utils.cpp)
add_executable(day08 08.cpp Utils.cpp)

foreach (day_target IN ITEMS day01 day02 day03 day04 day05 day06 day07 day08)
    target_compile_definitions(${day_target} PRIVATE AOC_PROJECT_DIR="${CMAKE_CURRENT_SOURCE_DIR}")
    target_link_libraries(${day_target} PRIVATE winhttp)
endforeach ()
