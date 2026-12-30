# Fails if one of the libraries in LIBS defines or refers to a symbol of the
# Lean runtime, of the Lean model's type check, or of hobbes-leancheck:
#
#   cmake -DNM=<nm> "-DLIBS=<library>;<library>" -P NoLeanInLib.cmake
#
# libhobbes never has the Lean runtime in it (see hobbes-leancheck in
# CMakeLists.txt); this is the test that it stays so.
foreach(lib ${LIBS})
  if(NOT EXISTS ${lib})
    # (a library that was not built has nothing in it)
    message(STATUS "not built: ${lib}")
    continue()
  endif()
  execute_process(COMMAND ${NM} ${lib} OUTPUT_VARIABLE symbols ERROR_QUIET RESULT_VARIABLE failed)
  if(failed)
    message(FATAL_ERROR "cannot list the symbols of ${lib} with ${NM}")
  endif()
  string(REGEX MATCH "[ \t]_?(lean_[a-z_0-9]+|initialize_Hobbes[A-Za-z_0-9]*|hobbes_lean_check|_ZN[0-9]*K?11hobbes_lean[A-Za-z_0-9]*)\n" found "${symbols}")
  if(found)
    string(STRIP "${found}" found)
    message(FATAL_ERROR "${lib} has a symbol of the Lean model's type check or of the Lean runtime: ${found}")
  endif()
endforeach()
message(STATUS "no symbol of Lean in: ${LIBS}")
