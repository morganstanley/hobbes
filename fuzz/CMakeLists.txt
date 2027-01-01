# libFuzzer harnesses for the surfaces that consume untrusted bytes -- the
# binary type decoder, the fregion file reader, the parser, hog's
# transaction stream and the shared-memory queue -- and for the type checker behind the parser, which is
# a robustness target rather than a trust boundary (see fuzz_typecheck_expr.C).
#
# With a Clang that ships libFuzzer (upstream/Homebrew Clang; AppleClang does
# not), each harness builds as a real fuzzer. Otherwise it builds as a
# standalone runner that replays files given on the command line, so crash
# reproducers can be checked with any compiler. Combine with
# -DUSE_ASAN_AND_UBSAN=ON to catch silent out-of-bounds reads.

# A fuzzing service supplies its own engine to link against rather than
# libFuzzer via -fsanitize=fuzzer: OSS-Fuzz passes $LIB_FUZZING_ENGINE, which
# selects between libFuzzer, AFL++, honggfuzz and centipede and may be either a
# library path or a flag. It is handed to the linker as-is. Instrumentation is
# unaffected -- that comes from -fsanitize=fuzzer-no-link, which BUILD_FUZZERS
# applies to the whole build.
set(FUZZING_ENGINE_LIB "" CACHE STRING
    "Fuzzing engine to link harnesses against (e.g. OSS-Fuzz's LIB_FUZZING_ENGINE); libFuzzer via -fsanitize=fuzzer when empty")

# Clang is the usual source of libFuzzer, but having Clang is not the same as
# having it: a distribution can package the sanitizer runtimes separately, and
# then -fsanitize=fuzzer compiles and fails to link. Ask the toolchain instead
# of assuming, so that turning BUILD_FUZZERS on cannot break a build that only
# wants the corpus replayed -- the standalone runner replays it just as well.
include(CheckCXXSourceCompiles)
if(CMAKE_CXX_COMPILER_ID STREQUAL "Clang" AND NOT FUZZ_STANDALONE)
  # append rather than replace, and put back whatever was there: a toolchain
  # file may have set flags the probe needs to compile at all (a sysroot, a
  # stdlib), and the rest of the configuration needs them after it
  set(saved_required_flags "${CMAKE_REQUIRED_FLAGS}")
  set(CMAKE_REQUIRED_FLAGS "${CMAKE_REQUIRED_FLAGS} -fsanitize=fuzzer")
  check_cxx_source_compiles("
    #include <cstddef>
    #include <cstdint>
    extern \"C\" int LLVMFuzzerTestOneInput(const uint8_t*, size_t) { return 0; }
  " HAVE_LIBFUZZER)
  set(CMAKE_REQUIRED_FLAGS "${saved_required_flags}")
  unset(saved_required_flags)
endif()

if(FUZZ_STANDALONE)
  set(fuzz_driver standalone_main.C)
  set(fuzz_flags "")
  message(STATUS "fuzzers: building standalone replay runners (FUZZ_STANDALONE)")
elseif(FUZZING_ENGINE_LIB)
  set(fuzz_driver "")
  set(fuzz_flags "")
  message(STATUS "fuzzers: linking against externally supplied engine ${FUZZING_ENGINE_LIB}")
elseif(HAVE_LIBFUZZER)
  set(fuzz_driver "")
  set(fuzz_flags -fsanitize=fuzzer)
  message(STATUS "fuzzers: building with libFuzzer (${CMAKE_CXX_COMPILER_ID})")
else()
  set(fuzz_driver standalone_main.C)
  set(fuzz_flags "")
  message(STATUS "fuzzers: ${CMAKE_CXX_COMPILER_ID} has no libFuzzer; building standalone reproducer runners")
endif()

function(add_fuzzer name)
  add_executable(${name} ${ARGN} ${fuzz_driver})
  target_link_libraries(${name} PRIVATE hobbes)
  if(fuzz_flags)
    target_compile_options(${name} PRIVATE ${fuzz_flags})
    target_link_options(${name} PRIVATE ${fuzz_flags})
  endif()
  if(FUZZING_ENGINE_LIB AND NOT FUZZ_STANDALONE)
    # as a link library rather than a link option: the engine is often a static
    # archive, which only resolves symbols in objects that precede it
    target_link_libraries(${name} PRIVATE ${FUZZING_ENGINE_LIB})
  endif()
endfunction()

add_fuzzer(fuzz-type-decode fuzz_type_decode.C)
add_fuzzer(fuzz-fregion-reader fuzz_fregion_reader.C)
add_fuzzer(fuzz-parse-expr fuzz_parse_expr.C)
add_fuzzer(fuzz-typecheck-expr fuzz_typecheck_expr.C)
add_fuzzer(fuzz-hog-session
  fuzz_hog_session.C
  ${CMAKE_SOURCE_DIR}/bin/hog/hstore_bridge.C
  ${CMAKE_SOURCE_DIR}/bin/hog/session.C
  ${CMAKE_SOURCE_DIR}/bin/hog/boot/gen/boot.C)
# boot.C includes a header the build generates (see embed_boot_scripts)
add_dependencies(fuzz-hog-session bootdata)

# the two ends of a shared-memory queue, with a peer that changes it in front
# of each load (see fuzz_queue_peer.C). Clang makes a call there when asked to,
# and only along with a level of coverage ("edge"): without one it says nothing
# and makes no calls. Any other compiler gets a peer that moves between calls.
add_fuzzer(fuzz-queue-peer fuzz_queue_peer.C)
set(peer_flags -fsanitize-coverage=edge,trace-loads)
set(saved_required_flags "${CMAKE_REQUIRED_FLAGS}")
set(CMAKE_REQUIRED_FLAGS "${CMAKE_REQUIRED_FLAGS} ${peer_flags}")
check_cxx_source_compiles("
  #include <cstdint>
  #define HOOK __attribute__((no_sanitize(\"coverage\")))
  extern \"C\" {
  HOOK void __sanitizer_cov_load1(uint8_t*) {}
  HOOK void __sanitizer_cov_load2(uint16_t*) {}
  HOOK void __sanitizer_cov_load4(uint32_t*) {}
  HOOK void __sanitizer_cov_load8(uint64_t*) {}
  HOOK void __sanitizer_cov_load16(__uint128_t*) {}
  }
  int main(int, char** argv) { return argv[0][0] == 0; }
" HAVE_TRACE_LOADS)
set(CMAKE_REQUIRED_FLAGS "${saved_required_flags}")
unset(saved_required_flags)
if(HAVE_TRACE_LOADS)
  target_compile_options(fuzz-queue-peer PRIVATE ${peer_flags})
  target_compile_definitions(fuzz-queue-peer PRIVATE HOBBES_PEER_MOVES_AT_LOADS)
endif()

# the compiler against the Lean model's type check (fuzz_lean_check.C). Only
# in a build that asks for the model's check: in this process with
# HOBBES_LEAN_CHECK, or with HOBBES_LEAN_FUZZ_LINES as a harness that has no
# Lean runtime in it and writes each expression for the check to be made
# afterwards
if(HOBBES_LEAN_FUZZ_LINES)
  add_fuzzer(fuzz-lean-check fuzz_lean_check.C ${CMAKE_SOURCE_DIR}/lean/difftest/termwriter.C)
elseif(HOBBES_LEAN_CHECK)
  add_fuzzer(fuzz-lean-check fuzz_lean_check.C)
  hobbes_link_leancheck(fuzz-lean-check)
endif()

# Replay each harness's checked-in corpus as part of `ctest`.
#
# The corpus is where reproducers land when a fuzzing service reports a crash,
# and until now nothing in a normal build ran them: the harnesses are only
# built when BUILD_FUZZERS is on, and the seeds reached a fuzzer only through
# the zips oss-fuzz-build.sh hands to OSS-Fuzz and ClusterFuzzLite. Replaying
# them here costs a few minutes under sanitizers, nearly all of it typecheck-expr,
# and turns them into a regression test that runs under whatever sanitizers
# the build was configured with, on every compiler in the matrix.
function(add_corpus_replay_test harness corpus)
  set(dir "${CMAKE_CURRENT_SOURCE_DIR}/corpus/${corpus}")
  if(NOT IS_DIRECTORY "${dir}")
    return()
  endif()

  add_test(
    NAME ${harness}-corpus
    COMMAND ${CMAKE_COMMAND}
            -DHARNESS=$<TARGET_FILE:${harness}>
            -DCORPUS=${dir}
            -P ${CMAKE_CURRENT_SOURCE_DIR}/replay-corpus.cmake)

  # Hobbes reclaims evaluation memory by resetting an arena rather than
  # freeing objects one at a time, so a leak check at exit reports
  # transaction-scoped data as lost by design -- which is why the .options
  # files shipped to OSS-Fuzz carry detect_leaks=0. ctest does not read those,
  # so say it here. LSAN_OPTIONS rather than ASAN_OPTIONS: it is read second
  # for leak settings, and so does not discard the rest of a build's ASan
  # configuration.
  set_tests_properties(${harness}-corpus PROPERTIES
    ENVIRONMENT "LSAN_OPTIONS=detect_leaks=0")
endfunction()

add_corpus_replay_test(fuzz-type-decode type-decode)
add_corpus_replay_test(fuzz-fregion-reader fregion-reader)
add_corpus_replay_test(fuzz-parse-expr parse-expr)
add_corpus_replay_test(fuzz-typecheck-expr typecheck-expr)
add_corpus_replay_test(fuzz-hog-session hog-session)
add_corpus_replay_test(fuzz-queue-peer queue-peer)
# (in the build without the Lean runtime the harness only writes lines, for a
# check that is not made here)
if(HOBBES_LEAN_CHECK AND NOT HOBBES_LEAN_FUZZ_LINES)
  add_corpus_replay_test(fuzz-lean-check lean-check)
endif()
