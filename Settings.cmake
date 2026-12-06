include_guard()

message("-- Including settings")
set(CMAKE_CXX_STANDARD 17)
set(CMAKE_CXX_STANDARD_REQUIRED ON)

if(MSVC)
  add_compile_options(/MP)
endif()

# Sanitizers. All off by default; enable with e.g.
#   cmake -DQUACKLE_SANITIZE_ADDRESS=ON ...
# in a fresh build directory (sanitizers change codegen and the runtime
# libraries linked in, so don't flip them on in an existing build tree).
#
# Address and Thread cannot be combined; Undefined pairs with either.
option(QUACKLE_SANITIZE_ADDRESS
  "Build with AddressSanitizer: detects use-after-free, buffer overflow, leaks" OFF)
option(QUACKLE_SANITIZE_UNDEFINED
  "Build with UndefinedBehaviorSanitizer: detects UB such as signed overflow, bad shifts, misaligned access" OFF)
option(QUACKLE_SANITIZE_THREAD
  "Build with ThreadSanitizer: detects data races (incompatible with ASan)" OFF)

option(QUACKLE_HARDEN_CONTAINERS
  "Build with standard-library container assertions: catches back()/front() on an empty container and out-of-range operator[]" OFF)

option(QUACKLE_FUZZ
  "Instrument for libFuzzer and build the targets in fuzz/; implies QUACKLE_HARDEN_CONTAINERS" OFF)

set(_quackle_sanitizers "")
set(_quackle_sanitizer_flags "")

if(QUACKLE_SANITIZE_ADDRESS AND QUACKLE_SANITIZE_THREAD)
  message(FATAL_ERROR
    "QUACKLE_SANITIZE_ADDRESS and QUACKLE_SANITIZE_THREAD are mutually exclusive; enable only one.")
endif()

if(QUACKLE_FUZZ)
  if(NOT CMAKE_CXX_COMPILER_ID MATCHES "Clang")
    message(FATAL_ERROR "QUACKLE_FUZZ needs clang: libFuzzer ships with clang alone, not with cl.exe or gcc.")
  endif()
  if(MSVC)
    message(FATAL_ERROR "QUACKLE_FUZZ needs the clang driver for linking, which clang-cl does not provide. Fuzz on macOS or Linux.")
  endif()
  set(QUACKLE_HARDEN_CONTAINERS ON)
  # Tree-wide, not just the fuzz target: libFuzzer steers by coverage of the
  # code under test.
  add_compile_options(-fsanitize=fuzzer-no-link)
endif()

if(QUACKLE_HARDEN_CONTAINERS)
  if(MSVC)
    # _ITERATOR_DEBUG_LEVEL is the near equivalent, but it changes the container
    # ABI, so the Qt we link against would have to be built to match.
    message(STATUS "    container assertions: unavailable with the MSVC STL")
  else()
    include(CheckCXXSourceCompiles)
    set(CMAKE_REQUIRED_DEFINITIONS "-D_LIBCPP_HARDENING_MODE=_LIBCPP_HARDENING_MODE_DEBUG")
    check_cxx_source_compiles(
      "#include <vector>\nint main() { std::vector<int> v(1); return v[0]; }"
      QUACKLE_HAVE_LIBCXX_HARDENING)
    unset(CMAKE_REQUIRED_DEFINITIONS)

    if(QUACKLE_HAVE_LIBCXX_HARDENING)
      # libc++ 18 and later. ABI-neutral, unlike the old _LIBCPP_DEBUG.
      add_compile_definitions(_LIBCPP_HARDENING_MODE=_LIBCPP_HARDENING_MODE_DEBUG)
    else()
      # _GLIBCXX_DEBUG would also catch end and invalidated iterators, but it
      # changes the container ABI; _GLIBCXX_ASSERTIONS does not.
      add_compile_definitions(_GLIBCXX_ASSERTIONS)
    endif()
  endif()
endif()

if(MSVC)
  # MSVC ships AddressSanitizer only. The compiler driver tells the linker
  # which sanitizer runtime to pull in, so no separate link flag is needed.
  if(QUACKLE_SANITIZE_ADDRESS)
    list(APPEND _quackle_sanitizers "address")
    add_compile_options(/fsanitize=address)
    # ASan is incompatible with edit-and-continue debug info and with the
    # runtime checks MSVC enables in Debug builds.
    add_compile_options($<$<CONFIG:Debug>:/Zi>)
    add_link_options(/INCREMENTAL:NO)
  endif()
  if(QUACKLE_SANITIZE_UNDEFINED)
    message(FATAL_ERROR "QUACKLE_SANITIZE_UNDEFINED is not supported by MSVC (no UBSan implementation).")
  endif()
  if(QUACKLE_SANITIZE_THREAD)
    message(FATAL_ERROR "QUACKLE_SANITIZE_THREAD is not supported by MSVC (no TSan implementation).")
  endif()
else()
  if(QUACKLE_SANITIZE_ADDRESS)
    list(APPEND _quackle_sanitizers "address")
  endif()
  if(QUACKLE_SANITIZE_UNDEFINED)
    list(APPEND _quackle_sanitizers "undefined")
  endif()
  if(QUACKLE_SANITIZE_THREAD)
    list(APPEND _quackle_sanitizers "thread")
  endif()

  if(_quackle_sanitizers)
    string(REPLACE ";" "," _quackle_sanitizer_list "${_quackle_sanitizers}")
    set(_quackle_sanitizer_flags "-fsanitize=${_quackle_sanitizer_list}")
    # Frame pointers and debug info: without them sanitizer reports have no
    # usable stack traces, which is the whole point of turning these on.
    add_compile_options(${_quackle_sanitizer_flags} -fno-omit-frame-pointer -g)
    add_link_options(${_quackle_sanitizer_flags})
  endif()

  if(QUACKLE_SANITIZE_UNDEFINED)
    # UBSan checks print and carry on by default; these die instead. Signed
    # overflow is left recoverable on purpose -- SECURITY.md says why.
    add_compile_options(
      -fno-sanitize-recover=bounds,object-size,null,alignment,shift,pointer-overflow,vla-bound,return,unreachable)
  endif()
endif()

message(STATUS "Sanitizers (all default OFF; set in a fresh build dir):")
message(STATUS "    QUACKLE_SANITIZE_ADDRESS   = ${QUACKLE_SANITIZE_ADDRESS}    (AddressSanitizer)")
message(STATUS "    QUACKLE_SANITIZE_UNDEFINED = ${QUACKLE_SANITIZE_UNDEFINED}    (UndefinedBehaviorSanitizer)")
message(STATUS "    QUACKLE_SANITIZE_THREAD    = ${QUACKLE_SANITIZE_THREAD}    (ThreadSanitizer, not combinable with ASan)")
message(STATUS "    QUACKLE_HARDEN_CONTAINERS  = ${QUACKLE_HARDEN_CONTAINERS}    (container assertions)")
message(STATUS "    QUACKLE_FUZZ               = ${QUACKLE_FUZZ}    (libFuzzer targets in fuzz/)")
if(_quackle_sanitizers)
  string(REPLACE ";" ", " _quackle_sanitizers_pretty "${_quackle_sanitizers}")
  message(STATUS "    -> enabled: ${_quackle_sanitizers_pretty}")
else()
  message(STATUS "    -> none enabled")
endif()
