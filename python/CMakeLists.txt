# Building locally on Windows without MSVC: use MinGW-w64 GCC (for example the
# one that ships with Rtools) and Ninja, then pip install ./python:
#   export PATH=/c/rtools45/x86_64-w64-mingw32.static.posix/bin:/c/rtools45/usr/bin:$PATH
#   export CMAKE_GENERATOR=Ninja CC=gcc CXX=g++
# The MinGW build links the GCC runtime statically, so the module imports
# without those DLLs on the PATH. Official wheels are built with each
# platform's usual compiler.
cmake_minimum_required(VERSION 3.18)
project(tidyfault_core LANGUAGES CXX)
set(CMAKE_CXX_STANDARD 17)
find_package(Python REQUIRED COMPONENTS Interpreter Development.Module)
find_package(pybind11 CONFIG REQUIRED)
if(EXISTS "${CMAKE_CURRENT_SOURCE_DIR}/../src/core/common.h")
  set(TF_CORE "${CMAKE_CURRENT_SOURCE_DIR}/../src/core")   # a git checkout: the R package's own files
else()
  set(TF_CORE "${CMAKE_CURRENT_SOURCE_DIR}/core")          # an unpacked sdist: the copy made when it was built
endif()
set(TF_SOURCES csrc/module.cpp csrc/bind_cutsets.cpp csrc/bind_prob.cpp)
if(MINGW)
  # A local build with MinGW-w64 GCC (e.g. Rtools): link the GCC runtime
  # statically, so no GCC DLLs are needed at import, and strip while linking.
  # pybind11's separate strip step can fail on Windows while a virus scanner
  # still holds the new file ("unable to copy file"), so NO_EXTRAS skips it.
  pybind11_add_module(_core NO_EXTRAS ${TF_SOURCES})
  target_link_options(_core PRIVATE -static-libgcc -static-libstdc++ -static -s)
else()
  pybind11_add_module(_core ${TF_SOURCES})
endif()
target_include_directories(_core PRIVATE "${TF_CORE}" "${CMAKE_CURRENT_SOURCE_DIR}/csrc")
target_compile_definitions(_core PRIVATE NOMINMAX)
install(TARGETS _core LIBRARY DESTINATION tidyfault)
