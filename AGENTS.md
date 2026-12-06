# AGENTS.md

## Project layout

Quackle is a cross-platform (macOS, Windows, Linux) crossword game AI/analysis tool, built with CMake across three components:

- `CMakeLists.txt` (root) - builds `libquackle`, the engine. No Qt dependency.
- `quackleio/CMakeLists.txt` - builds `libquackleio`. Depends on Qt.
- `quacker/CMakeLists.txt` - builds the `Quackle` application. Depends on libquackle and libquackleio; is the top-level build (it `add_subdirectory`s the other two, plus `test/` and the standalone utilities below).

Other top-level directories (`encodeleaves/`, `makegaddag/`, `makeminidawg/`, `gaddagize/`) build standalone one-off utilities, each with its own `CMakeLists.txt` pulled in by `quacker/CMakeLists.txt`.

## Build status

Builds work on all platforms: macOS, Windows, and Linux.

Qt5, Qt6.2.4, and Qt6.12.0 all build and run on macOS (Apple Silicon), including
universal (`x86_64;arm64`) builds.

- Qt 5.15.2 (`~/dev/qt/5.15.2`) - working
- Qt 6.2.4 (`~/dev/qt/6.2.4`) - working
- Qt 6.12.0 (`~/dev/qt/6.12.0`) - working

Linux uses the same Qt locations as macOS (`~/dev/qt/<ver>/...`).

Windows is only built against Qt 6.10.3, installed at `C:\dev\qt\<ver>\<arch>` (e.g. `C:\dev\qt\6.10.3\msvc2022_64`).

## Building (macOS)

From a build directory, configure against `quacker/` (which pulls in libquackle and libquackleio) and build with Ninja. `QT_VERSION` defaults to `6`. For Qt6:

```
cmake --fresh -DCMAKE_PREFIX_PATH=~/dev/qt/6.2.4/macos/ -GNinja -DCMAKE_OSX_ARCHITECTURES=x86_64 ../quacker/
ninja
```

For a universal build, set `-DCMAKE_OSX_ARCHITECTURES="x86_64;arm64"`.

For Qt5, add `-DQT_VERSION=5` and use the `clang_64/` subdirectory instead of `macos/`, e.g. `-DCMAKE_PREFIX_PATH=~/dev/qt/5.15.2/clang_64/`.

### Qt6 + AGL.framework on newer Xcode

Qt6 releases through 6.8 link `-framework AGL` (via `FindWrapOpenGL.cmake`) even though nothing
actually calls into it. Xcode 15+ dropped `AGL.framework` from the SDK, so linking fails there.
`quacker/CMakeLists.txt` works around this by removing AGL from the `WrapOpenGL::WrapOpenGL`
link interface right after `find_package(Qt6 ...)`.

## Sanitizers

Three CMake options, all `OFF` by default, defined in `Settings.cmake` (included by every
subproject, so they apply to the whole tree):

- `QUACKLE_SANITIZE_ADDRESS` - AddressSanitizer
- `QUACKLE_SANITIZE_UNDEFINED` - UndefinedBehaviorSanitizer
- `QUACKLE_SANITIZE_THREAD` - ThreadSanitizer

Their values are printed on every `cmake` configure, so check the configure output rather than
guessing what a build tree has enabled.

Address and Thread are mutually exclusive (configure fails if both are set); Address and Undefined
combine fine. On non-MSVC these add `-fsanitize=...` to compile and link, plus
`-fno-omit-frame-pointer -g` for usable stack traces. MSVC supports only AddressSanitizer;
requesting UBSan or TSan there is a configure error.

Set these in a **fresh** build directory. Toggling them in an existing tree only recompiles what
CMake considers dirty and can leave a half-instrumented binary.

```
cmake --fresh -DCMAKE_PREFIX_PATH=~/dev/qt/6.2.4/macos/ -GNinja \
    -DCMAKE_BUILD_TYPE=RelWithDebInfo -DQUACKLE_SANITIZE_ADDRESS=ON ../quacker/
```

## Test harness

`libquackle_test` (from `test/testharness.cpp`) is the harness. Everything is a `--mode` lever, e.g.
`./test/libquackle_test -m cputopology`. Add new test entry points there.

The `test/` build directory also produces `quackletest`, built from the root-level `quackletest.cpp`.
That one is legacy, is not being maintained, and may not survive. Don't run it and don't add to it.
It shares neither the modes nor the argument handling of the real harness, and an unrecognized
`--mode` doesn't error — it quietly falls through to self-play, which looks like a hang for several
minutes before you work out you ran the wrong binary.

## Regression testing

`test/regression/README.md` is the reference; read it before touching the suites. In short:
`test/regression/run_regression.py` drives the `libquackle_test` harness across its `--mode` levers
at a fixed seed and diffs against recorded goldens.

```
cmake --build build --target libquackle_test makegaddag
python3 test/regression/run_regression.py          # all suites; non-zero exit on failure
python3 test/regression/run_regression.py --list
```

Build `makegaddag` too: without it the driver runs degraded (same results, much slower).

**Run regression tests against a Release or RelWithDebInfo build, with `QUACKLE_SANITIZE_ADDRESS=ON`
where the toolchain allows it.** The suites are slow enough that an unoptimized Debug build wastes
real time, and they exercise a lot of engine code paths — which makes them the best ASan coverage
available. RelWithDebInfo is generally the better of the two, since a sanitizer report is far more
useful with debug info. Note that ASan itself slows things down; if a run is only checking goldens
and not hunting for memory errors, plain Release is fine.

Goldens are behavior assertions, not scratch files. Only re-record (`--record`) when a behavior
change is intended, and say so explicitly when reporting results — never re-record to make a
failing test pass.

## Security

`SECURITY.md` is the reference: which file formats are untrusted, what counts as
a security bug and what is only a correctness bug, where a parser fix belongs,
how to triage a sanitizer report, and how to run a fuzz campaign. Read it before
hardening a parser or acting on a sanitizer finding. It also lists what is
deliberately left unfixed, so don't "fix" those without asking.

## Code formatting

Run `clang-format` (config in `.clang-format`) on source files you add or modify.

## Comments

**The default is no comment.** Write one only to carry a fact the reader cannot get from the code
in front of them: an external constraint, a platform quirk, a workaround for someone else's bug, a
non-local invariant. This applies everywhere — source, CMake, CI YAML.

Assume an expert reader. They know C++, they know the platform APIs being called, and they can see
the signature. Before writing a comment, find the specific fact in it that such a reader could not
have deduced. If there isn't one, delete the comment; if there is one, that fact is the whole
comment.

One line. Two if the fact genuinely needs it. A comment longer than the code it introduces is
almost always wrong.

Never write these:

- **Restating the name.** `// Applies qos to the calling thread` above `applyThreadQoS(ThreadQoS qos)`.
- **Restating the signature.** `// Resize the pool to count threads at the given QoS` above
  `setThreadCount(size_t count, ThreadQoS qos)`.
- **Teaching a standard concept.** What thread QoS is, what a mutex does, what an enumerator named
  `Performance` means. The reader knows, and if they don't, the vendor's docs are better than ours.
- **Language tutorials.** How default arguments work, that a `switch` handles each case.
- **Narrating history.** What broke, the symptoms, how it was diagnosed, how a constant was
  arrived at. That belongs in the commit message.
- **Restating the platform names.** `// EnergyEfficient maps to QOS_CLASS_BACKGROUND` above the
  line that assigns `QOS_CLASS_BACKGROUND`.

The model to imitate, from `sim.cpp`:

```cpp
// EcoQoS; needs Windows 10 1809 or later, and an SDK that knows about it.
#ifdef THREAD_POWER_THROTTLING_CURRENT_VERSION
```

One line. It names the feature the opaque macro stands for and the reason the `#ifdef` exists —
neither is anywhere in the code — and says nothing about what the code does.

## Commit messages

A commit with LLM authorship in it — the code, the message, or both — carries a co-author trailer
naming the model:

```
Co-Authored-By: Claude <noreply@anthropic.com>
```

The human committer stays the author, so `git blame` and `git log --author` are unchanged for
anyone who doesn't ask; `git log --grep Co-Authored-By` is then the whole list. Name the assistant
rather than a generic "AI": which one it was, and therefore how much to trust the result, is the
part a later reader cannot reconstruct.
