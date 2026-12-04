# Checks that the CMake packages of LLVM and Clang installed by the depexts
# are usable, as frama-clang uses them (find_package(Clang)).
cmake_minimum_required(VERSION 3.13)
project(conf_libclang_test C CXX)
execute_process(COMMAND ${LLVM_CONFIG} --cmakedir
  OUTPUT_VARIABLE LLVM_CMAKEDIR OUTPUT_STRIP_TRAILING_WHITESPACE)
find_package(LLVM REQUIRED CONFIG PATHS ${LLVM_CMAKEDIR} NO_DEFAULT_PATH)
find_package(Clang REQUIRED CONFIG
  PATHS ${LLVM_CMAKEDIR}/../clang ${LLVM_LIBRARY_DIR}/cmake/clang
  NO_DEFAULT_PATH)
message(STATUS "LLVM ${LLVM_PACKAGE_VERSION}, Clang ${CLANG_INCLUDE_DIRS}")
