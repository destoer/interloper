#project config

cmake_minimum_required(VERSION 3.10)

project(interloper)

set(CMAKE_UNITY_BUILD ON)
set(CMAKE_EXPORT_COMPILE_COMMANDS ON)
set(CMAKE_CXX_STANDARD 20)
set(CMAKE_CXX_STANDARD_REQUIRED True)

# find_program(CLANG_TIDY_EXE "clang-tidy")



# if(CLANG_TIDY_EXE)
#     message(STATUS "clang-tidy found: ${CLANG_TIDY_EXE} ${CMAKE_BINARY_DIR}")
#     set(CMAKE_CXX_CLANG_TIDY ${CLANG_TIDY_EXE})
# 	set(CMAKE_CXX_CLANG_TIDY_EXPORT_FIXES_DIR ${CMAKE_BINARY_DIR})
# else()
#     message(WARNING "clang-tidy not found!")
# endif()

file(GLOB src_files
	"src/*.h"
	"src/main.cpp"
)



include_directories("src/headers")
include_directories("src/")

add_subdirectory("destoer-lib")
add_subdirectory("util")

add_executable(interloper ${src_files})
target_link_libraries(interloper destoer)