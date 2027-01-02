# 3.19 is needed for COMMAND_ERROR_IS_FATAL in the llvm-config calls below
cmake_minimum_required(VERSION 3.19)
project(hobbes)

set(CMAKE_MODULE_PATH ${CMAKE_MODULE_PATH} ${CMAKE_CURRENT_SOURCE_DIR}/cmake)

find_package(ZLIB REQUIRED)
include_directories(${ZLIB_INCLUDE_DIRS})

# readline, and the curses library it draws the terminal with, are for hi's
# prompt and nothing else: they are found here and linked into hi alone (below),
# so that a program that links libhobbes doesn't have to have either
find_package(Readline REQUIRED)

set(CURSES_NEED_NCURSES TRUE)
find_package(Curses REQUIRED)

# Prefer LLVM 12 when several LLVM installs are discoverable. LLVM's package
# version files only accept an exact major.minor match, so this probe fails on
# any other version, and a failed find_package caches LLVM_DIR-NOTFOUND --
# clobbering an explicitly provided -DLLVM_DIR. Only probe when the user
# hasn't chosen an install, and undo the probe's cache write if it fails.
if(NOT LLVM_DIR)
  find_package(LLVM 12 CONFIG QUIET)
  if(NOT LLVM_FOUND)
    unset(LLVM_DIR CACHE)
  endif()
endif()
find_package(LLVM REQUIRED CONFIG)
include_directories(SYSTEM ${LLVM_INCLUDE_DIRS})
add_definitions(${LLVM_DEFINITIONS})

# unless whoever is building hobbes chose one (a package manager's toolchain
# file does, to build hobbes with the standard its user builds with)
if(NOT DEFINED CMAKE_CXX_STANDARD)
  set(CMAKE_CXX_STANDARD 17)
endif()

message(STATUS "Found LLVM ${LLVM_PACKAGE_VERSION}")
message(STATUS "Using LLVMConfig.cmake in: ${LLVM_DIR}")
message(STATUS "Using LLVM binary dir: ${LLVM_TOOLS_BINARY_DIR}")

if (${LLVM_PACKAGE_VERSION} VERSION_LESS "3.6")
  set(jit_lib jit)
elseif(${LLVM_PACKAGE_VERSION} VERSION_LESS "11.0")
  set(jit_lib mcjit)
else()
  set(jit_lib mcjit orcjit)
endif()
IF(CMAKE_SYSTEM_PROCESSOR STREQUAL "x86_64")
  set(llvm_arch_lib x86)
ELSEIF(CMAKE_SYSTEM_PROCESSOR STREQUAL "aarch64" OR CMAKE_SYSTEM_PROCESSOR STREQUAL "arm64")
  set(llvm_arch_lib aarch64)
ENDIF()

find_program(llvm-config llvm-config PATHS ${LLVM_TOOLS_BINARY_DIR} NO_DEFAULT_PATH)
find_program(llvm-config llvm-config)
message(STATUS "Using LLVM config: ${llvm-config}")
if (${LLVM_PACKAGE_VERSION} VERSION_LESS "4.0")
  execute_process(COMMAND ${llvm-config} --libs ipo ${llvm_arch_lib} ${jit_lib}
                  OUTPUT_VARIABLE llvm_libs
                  OUTPUT_STRIP_TRAILING_WHITESPACE)
  execute_process(COMMAND ${llvm-config} --ldflags
                  OUTPUT_VARIABLE llvm_ldflags
                  OUTPUT_STRIP_TRAILING_WHITESPACE)
  execute_process(COMMAND ${llvm-config} --system-libs
                  OUTPUT_VARIABLE sys_libs
                  OUTPUT_STRIP_TRAILING_WHITESPACE)
else()
  execute_process(COMMAND ${llvm-config} --libs ipo ${llvm_arch_lib} ${jit_lib} --link-static
                  OUTPUT_VARIABLE llvm_libs
                  OUTPUT_STRIP_TRAILING_WHITESPACE
                  COMMAND_ERROR_IS_FATAL ANY)
  execute_process(COMMAND ${llvm-config} --ldflags
                  OUTPUT_VARIABLE llvm_ldflags
                  OUTPUT_STRIP_TRAILING_WHITESPACE)
  # The system libraries that LLVM's static libraries themselves need: the
  # terminal library, where LLVM was built to use terminfo, is the one that
  # matters. This used to be asked with an option (--ignore-libxml2) that
  # llvm-config doesn't have, so it failed and answered nothing, and the build
  # only linked because libhobbes linked curses for another reason.
  #
  # Three of the libraries it names are left out: libxml2, which none of the
  # components here use (and so needn't be installed); and zlib and zstd,
  # which are found and linked as packages, below and above. So is anything
  # that isn't a library name at all (an LLVM built by a package manager can
  # answer with that package manager's CMake target names).
  execute_process(COMMAND ${llvm-config} --system-libs --link-static ipo ${llvm_arch_lib} ${jit_lib}
                  OUTPUT_VARIABLE llvm_sys_libs
                  OUTPUT_STRIP_TRAILING_WHITESPACE
                  COMMAND_ERROR_IS_FATAL ANY)
  separate_arguments(llvm_sys_libs)
  set(sys_libs "")
  foreach(llvm_sys_lib ${llvm_sys_libs})
    if(NOT llvm_sys_lib MATCHES "::" AND NOT llvm_sys_lib MATCHES "^-l(xml2|z|zstd)$")
      list(APPEND sys_libs ${llvm_sys_lib})
    endif()
  endforeach()
endif()

# a zstd package may provide the shared library, the static one or both (and a
# package manager's may name its target for neither), so link the one that is there
find_package(zstd QUIET)
if(TARGET zstd::libzstd_shared)
  set(sys_libs ${sys_libs} zstd::libzstd_shared)
elseif(TARGET zstd::libzstd_static)
  set(sys_libs ${sys_libs} zstd::libzstd_static)
elseif(TARGET zstd::libzstd)
  set(sys_libs ${sys_libs} zstd::libzstd)
else()
  find_library(ZSTD_LIBRARY NAMES zstd)
  if(ZSTD_LIBRARY)
    set(sys_libs ${sys_libs} ${ZSTD_LIBRARY})
  endif()
endif()

message(STATUS "llvm libs: ${llvm_libs}")
message(STATUS "llvm ldflags: ${llvm_ldflags}")
message(STATUS "llvm syslibs: ${sys_libs}")

file(GLOB_RECURSE lib_headers lib/*.H)
file(GLOB_RECURSE lib_source lib/*.C)
set(lib_files ${lib_headers} ${lib_source})
include_directories(include)

file(GLOB test_files test/*.C)
file(GLOB hi_files bin/hi/*.C)
file(GLOB_RECURSE hog_files bin/hog/*.C)
set(hog_main ${CMAKE_CURRENT_SOURCE_DIR}/bin/hog/main.C)
list(REMOVE_ITEM hog_files ${hog_main})

if(UNIX AND NOT APPLE)
  set(LINUX TRUE)
endif()

if(APPLE)
  set(sys_libs ${sys_libs} pthread dl)
  set(cxx_flags "-Wreorder")
endif()
if(LINUX)
  set(sys_libs ${sys_libs} pthread dl rt)
  set(cxx_flags "-Werror=old-style-cast -Werror -Wall -Wextra -Winit-self -Wreturn-type -Wunused-variable -Wsign-compare -Warray-bounds -Wunknown-pragmas -Wuninitialized -Wstrict-aliasing -Wunused-value -Wunused-label -Wswitch -Wcast-align -Wctor-dtor-privacy -Wmissing-noreturn -Wunused-parameter -Wreorder -Wno-deprecated-declarations")
  
  # Check for GCC-specific warning flags (GCC 11+)
  include(CheckCXXCompilerFlag)
  check_cxx_compiler_flag("-Wno-dangling-reference" COMPILER_SUPPORTS_WNO_DANGLING_REFERENCE)
  if(COMPILER_SUPPORTS_WNO_DANGLING_REFERENCE)
    set(cxx_flags "${cxx_flags} -Wno-dangling-reference")
  endif()
  
  check_cxx_compiler_flag("-Wno-mismatched-new-delete" COMPILER_SUPPORTS_WNO_MISMATCHED_NEW_DELETE)
  if(COMPILER_SUPPORTS_WNO_MISMATCHED_NEW_DELETE)
    set(cxx_flags "${cxx_flags} -Wno-mismatched-new-delete")
  endif()
endif()

set(CMAKE_CXX_FLAGS "${CMAKE_CXX_FLAGS} ${cxx_flags}")
set(CMAKE_CXX_FLAGS_DEBUG "-g")
set(CMAKE_CXX_FLAGS_RELEASE "-O2")

option(USE_ASAN_AND_UBSAN "Use address,undefined sanitizers" OFF)
if(USE_ASAN_UBSAN)
  message(DEPRECATION "USE_ASAN_UBSAN is deprecated (it previously had no effect); use USE_ASAN_AND_UBSAN")
  set(USE_ASAN_AND_UBSAN ON)
endif()
if(USE_ASAN_AND_UBSAN)
  # _FORTIFY_SOURCE doesn't play well with asan
  # https://github.com/google/sanitizers/issues/247
  add_definitions(-U_FORTIFY_SOURCE)
  add_compile_options("-fno-omit-frame-pointer;-fsanitize=address,undefined;-fno-optimize-sibling-calls;-fno-sanitize-recover=all")
  add_link_options("-fsanitize=address,undefined;-fno-optimize-sibling-calls;-fno-sanitize-recover=all")
  add_compile_options("$<$<OR:$<CXX_COMPILER_ID:Clang>,$<CXX_COMPILER_ID:AppleClang>>:-fsanitize=local-bounds,float-divide-by-zero,nullability,signed-integer-overflow,shift,integer-divide-by-zero>")
  add_link_options("$<$<OR:$<CXX_COMPILER_ID:Clang>,$<CXX_COMPILER_ID:AppleClang>>:-fsanitize=local-bounds,float-divide-by-zero,nullability,signed-integer-overflow,shift,integer-divide-by-zero>")
  add_compile_options("$<$<CXX_COMPILER_ID:GNU>:--param=max-vartrack-size=60000000>")
  message(STATUS "address and undefined sanitizers enabled")
endif()

# A build with this on has no net REPL listener, and no hog network transport,
# that anybody who can reach it can use: an installNetREPL overload without a
# shared secret or a NetREPLAuthenticator throws, on loopback and on a unix
# socket too, and hog refuses to listen or send over its built-in transport
# (install one with setNetServerFactory / setNetConnectionFactory). A program
# can ask for the same at run time with hobbes::requireNetREPLAuthentication().
# The tests of the Net group that need an unauthenticated listener are compiled
# but not run in a build with it on (TEST_UNAUTHENTICATED in test/Net.C).
option(HOBBES_REQUIRE_NETREPL_AUTH "Refuse a net REPL listener, and hog's network transport, without authentication" OFF)
if(HOBBES_REQUIRE_NETREPL_AUTH)
  add_compile_definitions(HOBBES_REQUIRE_NETREPL_AUTH)
  message(STATUS "net REPL listeners and hog's network transport require authentication")
endif()

# off for a build that only wants the libraries, hi and hog (a package of
# hobbes, say): the test suite is about a quarter of the build
option(BUILD_TESTING "Build the test suite (hobbes-test and mock-proc)" ON)

option(HOBBES_LEAN_CHECK "Build hobbes-leancheck, the Lean model's type check of what a program compiles, and link it into hi, hobbes-lean-export and fuzz-lean-check (needs Lean, and 'lake build HobbesCore:static HobbesCheck:static' in lean/)" OFF)
option(HOBBES_LEAN_FUZZ_LINES "Build fuzz-lean-check without the Lean runtime: it writes each expression for 'difftest --types' to check afterwards" OFF)
option(BUILD_FUZZERS "Build fuzzing harnesses (libFuzzer with Clang, standalone runners otherwise)" OFF)
# standalone runners even where libFuzzer is available, with the rest of the
# build left as it would be without the fuzzers: the harnesses then link
# against the same libhobbes as hobbes-test, which is what measuring a
# corpus's coverage beside the tests' needs (see fuzz/coverage.sh)
option(FUZZ_STANDALONE "Build the fuzzing harnesses as standalone replay runners, without fuzzer instrumentation" OFF)
if(BUILD_FUZZERS AND NOT FUZZ_STANDALONE AND CMAKE_CXX_COMPILER_ID STREQUAL "Clang")
  # instrument everything (not just the harnesses) so the fuzzers see
  # coverage inside libhobbes; the fuzzer runtime itself only links into the
  # harness executables
  add_compile_options(-fsanitize=fuzzer-no-link)
endif()

# The boot scripts (the prelude that every hobbes::cc compiles when it is made,
# and the one hog adds to it) are embedded in headers made here from the *.hob
# files, so that a change to a script is a change to what is built. The headers
# used to be checked in and regenerated by hand, which could be forgotten, and
# then the script and what was compiled were two different things.
#
# The headers are made by one target that the libraries and hog depend on rather
# than being listed among their sources, because hobbes and hobbes-pic both
# compile the file that includes one and would otherwise each have a rule to
# generate it. CONFIGURE_DEPENDS is so that a new script is picked up.
set(generated_include_dir ${CMAKE_BINARY_DIR}/generated)
set(embed_boot_scripts ${CMAKE_SOURCE_DIR}/cmake/EmbedBootScripts.cmake)
function(embed_boot_scripts boot_dir header)
  file(GLOB scripts CONFIGURE_DEPENDS ${boot_dir}/*.hob)
  add_custom_command(
    OUTPUT ${header}
    COMMAND ${CMAKE_COMMAND} -DBOOT_DIR=${boot_dir} -DOUTPUT=${header} -P ${embed_boot_scripts}
    DEPENDS ${scripts} ${embed_boot_scripts}
    COMMENT "Embedding boot scripts from ${boot_dir}"
    VERBATIM)
endfunction()
set(hobbes_bootdata ${generated_include_dir}/hobbes/boot/gen/bootdata.H)
set(hog_bootdata ${generated_include_dir}/hog/boot/gen/bootdata.H)
embed_boot_scripts(${CMAKE_SOURCE_DIR}/lib/hobbes/boot ${hobbes_bootdata})
embed_boot_scripts(${CMAKE_SOURCE_DIR}/bin/hog/boot ${hog_bootdata})
add_custom_target(bootdata DEPENDS ${hobbes_bootdata} ${hog_bootdata})
include_directories(${generated_include_dir})

add_library(hobbes STATIC ${lib_files})
add_dependencies(hobbes bootdata)
target_link_libraries(hobbes PUBLIC ${llvm_ldflags} ${llvm_libs} ${ZLIB_LIBRARIES} ${sys_libs})
add_library(hobbes-pic STATIC ${lib_files})
target_link_libraries(hobbes-pic PUBLIC ${llvm_ldflags} ${llvm_libs} ${ZLIB_LIBRARIES} ${sys_libs})
add_dependencies(hobbes-pic bootdata)
set_property(TARGET hobbes-pic PROPERTY POSITION_INDEPENDENT_CODE TRUE)

add_executable(hi ${hi_files})
target_include_directories(hi PRIVATE ${Readline_INCLUDE_DIRS} ${CURSES_INCLUDE_DIRS})
target_link_libraries(hi PUBLIC "-rdynamic" PRIVATE hobbes ${Readline_LIBRARIES} ${CURSES_LIBRARIES})
add_library(hog-core STATIC ${hog_files})
add_dependencies(hog-core bootdata)
target_link_libraries(hog-core PUBLIC hobbes)
add_executable(hog ${hog_main})
target_link_libraries(hog PRIVATE hog-core)

# hobbes-leancheck: the Lean model's type check of each function a program
# compiles (lean/difftest/leanswitch.H), for a program to link beside
# libhobbes. It is not part of libhobbes and is never linked into it: it
# brings in the Lean runtime, which is a shared library with its own
# allocator and unwinder. Only with HOBBES_LEAN_CHECK; without the option
# nothing here is built and no target is changed.
#
# The check is the Lean code of lean/, compiled to two static libraries by
#   (cd lean && lake build HobbesCore:static HobbesCheck:static)
# and the Lean runtime is the toolchain's shared one. LEAN_SYSROOT is what
# 'lean --print-prefix' says, run in lean/ so that it is the toolchain
# lean/lean-toolchain names
if(HOBBES_LEAN_CHECK)
  if(NOT LEAN_SYSROOT)
    execute_process(COMMAND lean --print-prefix WORKING_DIRECTORY ${CMAKE_SOURCE_DIR}/lean
      OUTPUT_VARIABLE LEAN_SYSROOT OUTPUT_STRIP_TRAILING_WHITESPACE RESULT_VARIABLE lean_prefix_failed)
    if(lean_prefix_failed)
      message(FATAL_ERROR "HOBBES_LEAN_CHECK needs Lean: 'lean --print-prefix' failed in ${CMAKE_SOURCE_DIR}/lean (or set LEAN_SYSROOT)")
    endif()
  endif()
  set(HOBBES_LEAN_LIBDIR ${CMAKE_SOURCE_DIR}/lean/.lake/build/lib CACHE PATH "Where lake put libHobbesCheck.a and libHobbesCore.a")
  # (the libraries need not be there yet when this is configured:
  # lean/difftest.sh builds them before it builds the exporter)
  add_library(hobbes-leancheck STATIC lean/difftest/termwriter.C lean/difftest/leancheck.C lean/difftest/leanswitch.C)
  target_compile_definitions(hobbes-leancheck PUBLIC HOBBES_LEAN_CHECK)
  # (lean.h is C, and not written to this project's warnings)
  set_source_files_properties(lean/difftest/leancheck.C PROPERTIES COMPILE_OPTIONS "-isystem;${LEAN_SYSROOT}/include")
  target_link_directories(hobbes-leancheck PUBLIC ${LEAN_SYSROOT}/lib/lean)
  # libleanshared.so has its own unwinder inside it and exports part of it
  # (_Unwind_RaiseException and some of what goes with it). Found before
  # libgcc_s, those would be what libstdc++ throws the program's exceptions
  # with, mixed with the rest of libgcc's, and the first exception thrown
  # would end the program. So libgcc_s is named first, and kept
  if(UNIX AND NOT APPLE)
    target_link_libraries(hobbes-leancheck PUBLIC -Wl,--push-state,--no-as-needed gcc_s -Wl,--pop-state)
  endif()
  target_link_libraries(hobbes-leancheck PUBLIC hobbes
    ${HOBBES_LEAN_LIBDIR}/libHobbesCheck.a ${HOBBES_LEAN_LIBDIR}/libHobbesCore.a
    Init_shared leanshared_1 leanshared)
  # a program that has the check: it finds the Lean runtime where the
  # toolchain has it
  function(hobbes_link_leancheck target)
    target_link_libraries(${target} PRIVATE hobbes-leancheck)
    set_property(TARGET ${target} APPEND PROPERTY BUILD_RPATH ${LEAN_SYSROOT}/lib/lean)
  endfunction()
  foreach(lib hobbes hobbes-pic)
    foreach(prop LINK_LIBRARIES INTERFACE_LINK_LIBRARIES)
      get_target_property(linked ${lib} ${prop})
      if("${linked}" MATCHES "leancheck|leanshared|Init_shared|HobbesCheck|HobbesCore")
        message(FATAL_ERROR "${lib} must not link the Lean model's type check or the Lean runtime (${prop}: ${linked})")
      endif()
    endforeach()
  endforeach()
  # hi with the switch: HOBBES_LEAN_CHECK=report hi ... (lean/difftest/hicheck.C)
  target_sources(hi PRIVATE lean/difftest/hicheck.C)
  hobbes_link_leancheck(hi)
endif()

# before add_subdirectory(fuzz): the corpus replay tests it registers only
# take effect in a directory where testing is already enabled
enable_testing()

if(BUILD_FUZZERS)
  add_subdirectory(fuzz)
endif()

if(BUILD_TESTING)
  add_executable(mock-proc test/mocks/proc.C)
  # hi's web server is tested in-process (test/HTTP.C)
  add_executable(hobbes-test ${test_files} bin/hi/www.C)
  target_link_libraries(hobbes-test PRIVATE hobbes hog-core)
  # the tests use std::filesystem, which the libstdc++ of GCC 8 keeps in a
  # library of its own (libstdc++fs), whichever compiler uses it. Where it is
  # the only libstdc++, leaving that out fails to link; where a newer
  # libstdc++.so is installed too, the tests link to its std::filesystem,
  # whose layout of a path is not GCC 8's, and crash taking one apart. So ask
  # the library which release it is rather than try to link.
  include(CheckCXXSourceCompiles)
  check_cxx_source_compiles("
    #include <cstddef>
    #if defined(_GLIBCXX_RELEASE) && _GLIBCXX_RELEASE < 9
    #error libstdc++ before 9 keeps std::filesystem in libstdc++fs
    #endif
    int main() { return 0; }" HOBBES_FILESYSTEM_IN_LIBSTDCXX)
  if(NOT HOBBES_FILESYSTEM_IN_LIBSTDCXX)
    target_link_libraries(hobbes-test PRIVATE stdc++fs)
  endif()
  # the test suite again, with a file that watches what the tests compile and
  # writes each expression, as the compiler types it, for the Lean model in
  # lean/ to check (lean/difftest.sh); not part of a normal build
  add_executable(hobbes-lean-export EXCLUDE_FROM_ALL ${test_files} bin/hi/www.C lean/difftest/export.C lean/difftest/leanswitchtest.C lean/difftest/resolutions.C lean/difftest/typecodec.C lean/difftest/exprcodec.C lean/difftest/fregion.C lean/difftest/fregionvalues.C lean/difftest/strlit.C lean/difftest/uncompresslen.C lean/difftest/uncompress.C lean/difftest/layout.C lean/difftest/netframe.C lean/difftest/match.C lean/difftest/preludeeq.C lean/difftest/blockcodec.C lean/difftest/nethandshake.C lean/difftest/netrecord.C lean/difftest/netreply.C lean/difftest/regex.C lean/difftest/rangecut.C lean/difftest/epswalk.C lean/difftest/dfafn.C lean/difftest/capture.C lean/difftest/preludetypes.C lean/difftest/consrecord.C lean/difftest/hogwire.C lean/difftest/hogsegment.C lean/difftest/safemarks.C lean/difftest/httprequest.C lean/difftest/wwwtext.C lean/difftest/cseriesbits.C lean/difftest/cseriescoder.C)
  target_include_directories(hobbes-lean-export PRIVATE test)
  target_link_libraries(hobbes-lean-export PRIVATE hobbes hog-core)
  if(NOT HOBBES_FILESYSTEM_IN_LIBSTDCXX)
    target_link_libraries(hobbes-lean-export PRIVATE stdc++fs)
  endif()
  # the model's type check of what the exporter writes, made in its own
  # process, is the hobbes-leancheck library where there is one
  # (HOBBES_LEAN_CHECK, above); without it the exporter has the translation
  # alone, and a check that says it is not there
  if(HOBBES_LEAN_CHECK)
    hobbes_link_leancheck(hobbes-lean-export)
  else()
    target_sources(hobbes-lean-export PRIVATE lean/difftest/termwriter.C lean/difftest/leancheck.C)
  endif()
  # the Lean runtime is never part of libhobbes: a program that wants the
  # model's check links hobbes-leancheck beside it. This fails if a symbol of
  # the Lean runtime, of the model or of hobbes-leancheck is in either library
  add_test(NAME hobbes-lib-has-no-lean
    COMMAND ${CMAKE_COMMAND} -DNM=${CMAKE_NM} "-DLIBS=$<TARGET_FILE:hobbes>;$<TARGET_FILE:hobbes-pic>"
            -P ${CMAKE_SOURCE_DIR}/cmake/NoLeanInLib.cmake)
  # One ctest test per test group, each in a process of its own, rather than one
  # test that runs every group in a single process.
  #
  # A hobbes-test process only grows: every hobbes::cc a test makes compiles the
  # prelude, the JIT keeps what it compiled, and the type memo is global. Run as
  # one process under ASan the suite reached 8GB against LLVM 18 and 13.5GB
  # against LLVM 16 (whose ORC JIT was a lazy one then, and held more per
  # compiler), on a CI runner with 16GB of memory and 3GB of swap -- and the
  # kernel's OOM killer then took it, which ctest reports as "Subprocess killed"
  # with nothing else to go on.
  # A group at a time, the peak is that of the largest group.
  #
  # The group names are the file names (test/Safe.C holds TEST(Safe, ...));
  # hobbes-test-groups below fails if a group is ever defined that this misses.
  #
  # The groups hold one RESOURCE_LOCK between them, so they still run one after
  # another however ctest is invoked, as they did inside one process: several of
  # them use fixed ports and fixed names under /tmp. The lock leaves them free to
  # run beside the other tests, as the single hobbes-test did.
  #
  # Running the hobbes-test binary with no arguments still runs every group.
  set(test_groups "")
  foreach(test_file IN LISTS test_files)
    get_filename_component(test_group "${test_file}" NAME_WE)
    if(NOT test_group STREQUAL "Main")
      list(APPEND test_groups "${test_group}")
    endif()
  endforeach()
  list(SORT test_groups)
  foreach(test_group IN LISTS test_groups)
    add_test(NAME hobbes-test-${test_group} COMMAND hobbes-test --tests ${test_group})
    set_tests_properties(hobbes-test-${test_group} PROPERTIES RESOURCE_LOCK hobbes-test)
  endforeach()
  list(JOIN test_groups "," test_groups_arg)
  add_test(
    NAME hobbes-test-groups
    COMMAND ${CMAKE_COMMAND}
            -DHOBBES_TEST=$<TARGET_FILE:hobbes-test>
            -DGROUPS=${test_groups_arg}
            -P ${CMAKE_CURRENT_SOURCE_DIR}/cmake/CheckTestGroups.cmake)
  add_test(NAME rosetta-examples COMMAND bash ${CMAKE_SOURCE_DIR}/examples/rosetta/run_tests.sh $<TARGET_FILE:hi>)
  # 'hi --check' on one script: it exits with 0 and reports the syntax as OK
  add_test(
    NAME hi-check
    COMMAND ${CMAKE_COMMAND}
            -DHI=$<TARGET_FILE:hi>
            -DSCRIPT=${CMAKE_SOURCE_DIR}/examples/rosetta/100-doors.hob
            -P ${CMAKE_CURRENT_SOURCE_DIR}/cmake/CheckHiCheck.cmake)
  find_package(Python COMPONENTS Interpreter)
  message("Python_EXECUTABLE " ${Python_EXECUTABLE})
  set_property(TARGET hobbes-test PROPERTY COMPILE_FLAGS "-DPYTHON_EXECUTABLE=\"${Python_EXECUTABLE}\" -DSCRIPT_DIR=\"${CMAKE_SOURCE_DIR}/scripts/\"")
  set_property(TARGET hobbes-lean-export PROPERTY COMPILE_FLAGS "-DPYTHON_EXECUTABLE=\"${Python_EXECUTABLE}\" -DSCRIPT_DIR=\"${CMAKE_SOURCE_DIR}/scripts/\"")
  install(TARGETS hobbes-test DESTINATION "bin")
endif()

install(TARGETS hobbes hobbes-pic DESTINATION "lib")
install(TARGETS hi hog DESTINATION "bin")
install(DIRECTORY "include/hobbes" DESTINATION "include")
install(DIRECTORY "scripts" DESTINATION "scripts")

