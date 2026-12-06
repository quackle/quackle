cmake_minimum_required (VERSION 3.16)

project (quackle-fuzz)

message("-- Configuring fuzz targets")

include("${CMAKE_CURRENT_SOURCE_DIR}/../Settings.cmake")

if(NOT QUACKLE_FUZZ)
	message(STATUS "    fuzz targets: off (set QUACKLE_FUZZ=ON in a fresh build dir)")
	return()
endif()

set(QT_VERSION "6" CACHE STRING "Version of Qt (anything past the first digit is ignored)")

if("${QT_VERSION}" MATCHES "^6")
	find_package(Qt6 REQUIRED COMPONENTS Core)
	set(_quackle_fuzz_qt_core Qt6::Core)
else()
	find_package(Qt5 REQUIRED COMPONENTS Core)
	set(_quackle_fuzz_qt_core Qt5::Core)
endif()

add_executable(fuzz_gcg fuzzgcg.cpp)
target_link_libraries(fuzz_gcg quackleio libquackle ${_quackle_fuzz_qt_core})

# Settings.cmake instruments the tree with fuzzer-no-link; only this target
# links libFuzzer's own main().
target_link_options(fuzz_gcg PRIVATE -fsanitize=fuzzer)
