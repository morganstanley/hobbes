# Runs 'hi --check' on one script and fails unless hi exits with 0 and says
# the script's syntax is OK. Run from CMakeLists.txt as the test 'hi-check':
#
#   cmake -DHI=<path to hi> -DSCRIPT=<path to a .hob file> -P CheckHiCheck.cmake
execute_process(
  COMMAND "${HI}" --check "${SCRIPT}"
  RESULT_VARIABLE status
  OUTPUT_VARIABLE out
  ERROR_VARIABLE err)

if(NOT status EQUAL 0)
  message(FATAL_ERROR "hi --check ${SCRIPT} exited with ${status}\n${out}${err}")
endif()

string(FIND "${out}" "${SCRIPT}: syntax OK" at)
if(at EQUAL -1)
  message(FATAL_ERROR "hi --check ${SCRIPT} did not report 'syntax OK'\n${out}${err}")
endif()
