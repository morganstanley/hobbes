# GCC 8.2 and LLVM 8, to build and test hobbes with (the gcc82-llvm8-build job
# of .github/workflows/build.yml, and .github/workflows/build-image.yml, which
# publishes this image so that the job need not build it).
#
# GCC 8.2 is still in use (it is the GCC of Red Hat's devtoolset-8), and its
# library differs from later GCC 8 releases': std::filesystem's
# create_directories, for one, makes nothing of a path that ends in '/'.
# No distribution has packages of both, and LLVM's own release binaries are
# built without RTTI, which hobbes needs, so LLVM is built here.
#
# This is GCC 8.2's compiler and library on Debian 9 (glibc 2.24). It is not
# Red Hat Enterprise Linux 7, whose glibc is 2.17.

# gcc:8.2.0
FROM docker.io/library/gcc@sha256:34f41ad5629dd75d2838076586818389f272949190701ef7e26cc4ed83730ce0 AS base

# (CMake's own binaries: Debian 9 has CMake 3.7, and hobbes needs 3.19)
ARG CMAKE_VERSION=3.31.6
ARG CMAKE_SHA256=5a1133ff103c71eb5120e2cc3de922733e7d8a26a98ae716397e8676adb367bf
RUN set -e; \
    curl -fsSL -o /tmp/cmake.tgz \
      "https://github.com/Kitware/CMake/releases/download/v${CMAKE_VERSION}/cmake-${CMAKE_VERSION}-linux-x86_64.tar.gz"; \
    echo "${CMAKE_SHA256}  /tmp/cmake.tgz" | sha256sum -c -; \
    mkdir -p /opt/cmake; \
    tar -xzf /tmp/cmake.tgz -C /opt/cmake --strip-components=1 --no-same-owner; \
    rm /tmp/cmake.tgz
ENV PATH=/opt/cmake/bin:$PATH

FROM base AS llvm
ARG LLVM_VERSION=8.0.0
ARG LLVM_SHA256=8872be1b12c61450cacc82b3d153eab02be2546ef34fa3580ed14137bb26224c
RUN set -e; \
    curl -fsSL -o /tmp/llvm.tar.xz "https://releases.llvm.org/${LLVM_VERSION}/llvm-${LLVM_VERSION}.src.tar.xz"; \
    echo "${LLVM_SHA256}  /tmp/llvm.tar.xz" | sha256sum -c -; \
    mkdir -p /tmp/llvm-src; \
    tar -xJf /tmp/llvm.tar.xz -C /tmp/llvm-src --strip-components=1 --no-same-owner; \
    cmake -S /tmp/llvm-src -B /tmp/llvm-build \
      -DCMAKE_BUILD_TYPE=Release \
      -DCMAKE_INSTALL_PREFIX=/opt/llvm8 \
      -DLLVM_TARGETS_TO_BUILD=X86 \
      -DLLVM_ENABLE_RTTI=ON \
      -DLLVM_ENABLE_EH=ON \
      -DLLVM_ENABLE_TERMINFO=OFF \
      -DLLVM_ENABLE_LIBXML2=OFF \
      -DLLVM_INCLUDE_TESTS=OFF \
      -DLLVM_INCLUDE_EXAMPLES=OFF \
      -DLLVM_INCLUDE_BENCHMARKS=OFF \
      -DLLVM_INCLUDE_DOCS=OFF; \
    cmake --build /tmp/llvm-build -j"$(nproc)" --target install; \
    rm -rf /tmp/llvm.tar.xz /tmp/llvm-src /tmp/llvm-build

FROM base
COPY --from=llvm /opt/llvm8 /opt/llvm8
ENV LLVM_DIR=/opt/llvm8/lib/cmake/llvm
