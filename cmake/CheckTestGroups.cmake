# Check that ctest runs every group of tests that hobbes-test holds.
#
# CMakeLists.txt registers one ctest test per test group, and takes the groups
# from the names of the files under test/. A TEST(Group, ...) whose group is
# not the name of a file would then be compiled into hobbes-test and run by
# nothing, so compare what the binary says it holds with what was registered.
#
# Expects HOBBES_TEST (the built executable) and GROUPS (the registered group
# names, separated by commas).

# a script run with -P starts with no policies set, and IN_LIST needs CMP0057
cmake_minimum_required(VERSION 3.19)

if(NOT DEFINED HOBBES_TEST OR NOT DEFINED GROUPS)
  message(FATAL_ERROR "CheckTestGroups: both HOBBES_TEST and GROUPS must be defined")
endif()

execute_process(
  COMMAND "${HOBBES_TEST}" --list_tests
  OUTPUT_VARIABLE listed
  RESULT_VARIABLE status)
if(NOT status EQUAL 0)
  message(FATAL_ERROR "CheckTestGroups: '${HOBBES_TEST} --list_tests' failed: ${status}")
endif()

string(REPLACE "," ";" registered "${GROUPS}")
string(STRIP "${listed}" listed)
string(REPLACE "\n" ";" defined "${listed}")

set(problems "")
foreach(group IN LISTS defined)
  if(NOT group IN_LIST registered)
    list(APPEND problems "group '${group}' is defined by a TEST() but no file test/${group}.C exists, so ctest does not run it")
  endif()
endforeach()
foreach(group IN LISTS registered)
  if(NOT group IN_LIST defined)
    list(APPEND problems "test/${group}.C defines no TEST(${group}, ...), so the ctest test hobbes-test-${group} runs nothing")
  endif()
endforeach()

if(problems)
  list(JOIN problems "\n  " report)
  message(FATAL_ERROR "CheckTestGroups: test groups and test files disagree:\n  ${report}")
endif()

list(LENGTH registered count)
message(STATUS "CheckTestGroups: ctest runs all ${count} test groups")
