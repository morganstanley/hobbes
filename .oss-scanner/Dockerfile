# Build environment for Anthropic's OSS Scanner (github.com/anthropics/oss-scanner),
# which builds this image with the checkout as the build context, then scans it
# with no network access. Everything the build and the tests need is fetched here.
#
# One build, in /src/build: optimized, with debug info and frame pointers, under
# AddressSanitizer and UndefinedBehaviorSanitizer, and with the fuzzing
# harnesses in fuzz/ built against libFuzzer. Those harnesses cover most of the
# untrusted-input surfaces in .oss-scanner/threat_model.md; the RPC and hi -w
# listeners have none, and are driven through the built hi and hog instead. A
# reproducer is most useful when a sanitizer says what went wrong. One build
# rather than a plain one beside it keeps the image inside the scanner's build
# time limit.

FROM ubuntu:24.04

# LLVM 18 from the distribution rather than apt.llvm.org: it is in the CI build
# matrix (build.yml) and is what the fuzzing builds use, and installing it this
# way needs no third-party repository. libclang-rt-18-dev carries the sanitizer
# and libFuzzer runtimes.
ENV DEBIAN_FRONTEND=noninteractive \
    CC=clang-18 \
    CXX=clang++-18
# APT_MIRROR names another mirror of the Ubuntu archive to install from, and
# is empty unless whoever builds the image sets it: the scanner's build does
# not, and gets the distribution's own archive. CI sets it (build.yml,
# oss-scanner-image) to the mirror in the cloud its runners are in, because the
# time this step takes from the distribution's archive varies a great deal
# there: usually under a minute, but five minutes in some runs and twenty in
# one. Packages are signed by the distribution wherever they are fetched from,
# and apt checks that. (A plain-http mirror: the base image has no CA
# certificates until this step installs them.)
ARG APT_MIRROR=
RUN if [ -n "$APT_MIRROR" ]; then \
      sed -i -E "s#https?://(archive|security)\\.ubuntu\\.com/ubuntu/?#${APT_MIRROR%/}/#g" \
        /etc/apt/sources.list.d/ubuntu.sources \
      && grep -q "${APT_MIRROR%/}/" /etc/apt/sources.list.d/ubuntu.sources; \
    fi \
    && apt-get -o Acquire::Retries=5 update \
    && apt-get -o Acquire::Retries=5 install -y --no-install-recommends \
      ca-certificates build-essential cmake make git python3 gdb \
      clang-18 llvm-18-dev libclang-18-dev libclang-rt-18-dev \
      libncurses-dev zlib1g-dev libreadline-dev libzstd-dev \
    && rm -rf /var/lib/apt/lists/*
ENV PATH=/usr/lib/llvm-18/bin:$PATH

# Evaluation memory is arena-scoped and reclaimed in bulk, so LeakSanitizer
# reports it as lost by design (doc/en/embedding/compiler.rst); the fuzz
# corpus tests and OSS-Fuzz run with leak detection off for the same reason.
ENV LSAN_OPTIONS=detect_leaks=0 \
    ASAN_OPTIONS=detect_container_overflow=0:detect_stack_use_after_return=1

# scanner contract: the checkout lives inside the image, at /src
COPY . /src
WORKDIR /src

# Release here is -O2 without NDEBUG (CMakeLists.txt sets its flags), so asserts
# stay in, and the unused-variable warnings an NDEBUG build turns into errors
# under -Werror do not arise.
RUN cmake -S /src -B /src/build \
      -DCMAKE_BUILD_TYPE=Release \
      -DCMAKE_C_FLAGS="-g -fno-omit-frame-pointer" \
      -DCMAKE_CXX_FLAGS="-g -fno-omit-frame-pointer" \
      -DLLVM_DIR=/usr/lib/llvm-18/lib/cmake/llvm \
      -DUSE_ASAN_AND_UBSAN=ON \
      -DBUILD_FUZZERS=ON \
    && cmake --build /src/build -j"$(nproc)"

# Run tests so the image is known to work: the fuzz corpus replays, and not
# the whole suite.
#
# Everything here is built under ASan and UBSan, which makes the suite slow:
# on a 4-CPU machine the build takes 8 to 10 minutes, and the whole suite
# (hobbes-test and the Rosetta Code examples) another 20. The scanner gives the
# whole build 45 minutes, so running all of it leaves little room on a slower
# machine.
#
# The corpus replays take two to four minutes, and are enough to show that the
# binaries, the sanitizer runtimes and the corpora in the image all work. The
# agent can run the full suite itself in the finished image, which
# .oss-scanner/threat_model.md tells it how to do.
#
# CI runs the suite under the same sanitizers in its
# linux-clang-ASanAndUBSan-build jobs, but not in the same build: those are
# Debug (-O0) and patch two functions out of -fsanitize=function
# (nix/ubsan_supp.patch), where this is -O2 and unpatched. A failure that needs
# this build shows up only when the suite is run in this image.
#
# The scanner wants an image whether or not a test fails, so a failure is only
# a warning. STRICT_TESTS=1 (CI, .github/workflows/build.yml,
# oss-scanner-image) makes it fail the build, so that what the scanner will run
# is known to pass before it gets there. Finding no tests to run is a failure
# too: ctest would otherwise call that a success.
ARG STRICT_TESTS=0
RUN cd /src/build && \
    { ctest --output-on-failure --no-tests=error -j"$(nproc)" --timeout 900 -R 'corpus$' \
      || { echo "WARNING: ctest reported failures"; [ "$STRICT_TESTS" != 1 ]; }; }
