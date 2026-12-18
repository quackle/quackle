# Security model

What Quackle treats as hostile input, what counts as a security bug, and how the
checks are run. Read this before hardening a parser or triaging a sanitizer
report.

## Untrusted input

Quackle is a desktop analysis tool. A hostile file reaches it because a user
opened one, so the attack surface is the file formats that arrive from other
people:

- **`.gcg` games** -- emailed, downloaded from a club or tournament site. The
  main surface, and the only one a user opens routinely.
- **`.dawg` / `.gaddag` lexicons** -- shared dictionaries, often built by
  someone else. Validated at load; see `LexiconParameters`.
- **`data/lexica/copyrights.txt`** -- the copyright line and logo filename for
  each dictionary, so it arrives with one. Its text reaches two labels and the
  About dialog, and its logo field names a file to load.
- **`data/strategy/<lexicon>/*`** -- the leave values and heuristics for a
  dictionary, keyed by its name, so they arrive with one too. Bounded at load;
  see `StrategyParameters`.
- **`data/alphabets/*.quackle_alphabet`** -- which letters exist, what they score
  and how many of each, picked by name in Preferences. The alphabet drives
  `AlphabetParameters::encode`, so it decides what the tile fields of every other
  format can become.

A lexicon is the unit that gets downloaded, and the rest arrive inside it: the
same zip that carries a `.dawg` and a `.gaddag` carries a `strategy/<lexicon>/`
directory, and an alphabet when the language is one the app does not ship. And
`DataManager::findDataFile` looks in the user data directory before the app's, so
dropping the lot in is all it takes to install.

Board layouts are the exception: they live in `QSettings`, written by the app
into the user's own registry or plist, and nothing reads a board from a file.
Treat them as trusted.

## What counts as a security bug

**In scope:** memory corruption, anything that could redirect control flow, and
anything that could read or exfiltrate memory the file has no business seeing.

**Out of scope:** a wrong score, a mangled board, an ugly error, or a file that
takes a long time to load. A user who opens a hostile game gets to see a wrong
game; that is a correctness bug, fixed on correctness grounds and on its own
schedule.

The test that separates the two is whether the bad value ends up **choosing a
memory location**. A score that overflows an `int` is a wrong number. The same
overflow reaching an array index, a `resize`, or an allocation size is the first
category. As of this writing no score, spread, or turn number in the tree
reaches an index or an allocation size, and the only raw memory writes are in
`fixedstring.h`, `LexiconParameters` and the loaders in `StrategyParameters`,
all bounds-checked.

One category sits outside that test, because it leaves the process: Quackle
writes files and widget text that something else interprets. A game report is
HTML, and the browser that opens it runs whatever the report says; Qt's
`AutoText` labels parse markup the same way. The game's own text -- a player
name, a title, a note -- is data in both places, and letting it become markup
there is a security bug even though nothing in Quackle's memory is touched.

## Where to fix a parser bug

The library (`libquackle`, `libquackleio`) is not being hardened as a
general-purpose API. The **GUI app** is what is being hardened. So when a
malformed file reaches an engine assumption, ask:

> Can the GUI produce the same state by itself?

- **No** -- validate at the trust boundary, in the reader, and leave the engine
  assumption intact and documented. Most gcg fixes are this.
- **Yes** -- fix it in the engine, because validating in the reader would leave
  the hole open. `GamePosition::deadwood` is the example: it overflowed a
  `LetterString` on a 7-player game, and the New Game dialog puts no limit on
  players, so no amount of gcg validation would have closed it.

## Standing mitigations

- **`FixedLengthString`** checks its capacity in release builds and calls
  `fixedStringViolation`, which is fatal. Deliberately not truncating: a
  silently shortened rack is a wrong game, a fatal abort is a contained one.
- **`Board::tilesOnBoard`** is the single place a move's extent is clipped to
  the grid. Every walk of a move's tiles goes through it; a new walk that
  doesn't is an out-of-bounds write into `m_letters`.
- **`LexiconParameters`** validates a dawg or gaddag at load (version, node
  bounds, letters in the alphabet, cycles).
- **`GCGIO::read`** bounds every field where it enters, refuses a file that
  names no player, and refuses a line that would use a position before one
  exists.
- **A rack carries no designated blank.** A blank already played as a letter is
  that letter plus `QUACKLE_BLANK_OFFSET`, while a rack's letters are indices
  into arrays that stop at the alphabet's last letter --
  `Generator::findstaticbest` counts `rack().tiles()` straight into `m_counts`.
  The gcg reader is where a lowercase rack letter becomes the blank it is.
- **`StrategyParameters`** bounds every index a strategy file picks: a
  superleave's length against `LetterString`'s capacity, a bogowin row and
  column against its table, and a syn2 or worths letter against the tiles a rack
  can hold. `loadVcPlace` was the only one that already did.
- **`FlexibleAlphabetParameters`** refuses an alphabet of more than
  `QUACKLE_MAXIMUM_ALPHABET_SIZE` letters, which is what a `Letter` indexes, what
  a `LetterBitset` holds, and what a blank's offset is added to.
- **Generated markup escapes the game's own text.** The report writer escapes
  player names into its HTML and reduces them to filename-safe characters for
  the images it writes beside it; the sites that build rich text for a `QLabel`
  or a `QMessageBox` escape what they interpolate. A new one of either is a
  place for a gcg to supply markup.

## Triaging a finding

| Finding | Meaning | Action |
| --- | --- | --- |
| ASan report | A path got past the guards | Always a bug. Fix. |
| `fixedStringViolation` from input no real file or GUI action produces | The guard worked; nothing was corrupted | Log it. Fix on correctness grounds, not as a security fix. |
| `fixedStringViolation` reachable from legitimate input | A real limitation | Fix, in the engine. |
| UBSan `signed-integer-overflow` | A wrong number | Not a finding. See the test above. |
| Slow load, large allocation | Proportional to input the user chose to open | Not a finding. |

## Running the checks

The regression suite is the routine check, and doubles as the best ASan coverage
available because it exercises so much engine code:

```
cmake --fresh -DCMAKE_PREFIX_PATH=~/dev/qt/6.12.0/macos/ -GNinja \
    -DCMAKE_BUILD_TYPE=RelWithDebInfo -DQUACKLE_SANITIZE_ADDRESS=ON ../quacker/
ninja libquackle_test makegaddag
python3 test/regression/run_regression.py
```

The levers in it that are specifically about malformed input:

- **`--mode=gcgfiles`** asserts *what* the reader does with a given shape of bad
  input -- refused outright, or read up to the bad line. Cases are spelled out
  in `test/testharness.cpp`.
- **`--mode=gcgcorpus`** reads every `.gcg` in `test/positions/malformed/` and
  asserts only that doing so is survivable. Drop a file in; no golden to
  re-record. This is where a minimized crasher goes. See that directory's
  README.
- **`--mode=lexiconfiles`** and **`--mode=strategyfiles`** write a candidate
  lexicon or strategy file into a temp directory and assert which ones load. A
  bound added to a loader belongs here.

Add `-DQUACKLE_HARDEN_CONTAINERS=ON` to any of them. It turns `back()` on an empty
container and an out-of-range `operator[]` into deterministic aborts, which
matters because **ASan catches those only by luck**: reading the end of a live
container touches mapped memory, so there is no shadow byte to trip over. The
gcg hardening had the evidence. One bug -- a position built from an empty player
list, so `GamePosition::location` dereferenced the end of it -- was reached from
three different files: ASan faulted on one and let the other two return a
corrupt game, the difference being nothing but allocator state.

That bug is also the limit of this option. An end-iterator dereference is a raw
pointer read; what the assertions catch is the `back()`-on-empty family, which
covered two of the three gcg crashes but not that one. Catching it needs full
debug iterators (`_GLIBCXX_DEBUG`), which changes the container ABI, so it is
worth a one-off campaign against a Qt built to match rather than a standing
option. Not available with the MSVC STL at all, for the same ABI reason.

## Fuzzing

`fuzz/fuzzgcg.cpp` is a libFuzzer target for the gcg reader. It needs the clang
driver, so it does not build on Windows (`clang-cl` links through `lld-link`,
which takes no `-fsanitize=fuzzer`). It needs no data directory and no working
directory: `DataManager`'s constructor installs the built-in English alphabet,
board and game parameters, and reading a gcg consults no lexicon.

```
cmake --fresh -DCMAKE_PREFIX_PATH=~/dev/qt/6.12.0/macos/ -GNinja \
    -DCMAKE_BUILD_TYPE=RelWithDebInfo \
    -DQUACKLE_SANITIZE_ADDRESS=ON -DQUACKLE_SANITIZE_UNDEFINED=ON \
    -DQUACKLE_FUZZ=ON ../quacker/
ninja fuzz_gcg

mkdir -p corpus
cp ../test/positions/*.gcg ../test/positions/malformed/*.gcg corpus/
./fuzz/fuzz_gcg -dict=../fuzz/gcg.dict -max_len=4096 -rss_limit_mb=4096 \
    -close_fd_mask=3 -jobs=8 corpus/
```

Why those settings:

- **The seed corpus matters more than the run length.** The repo's real `.gcg`
  files give the mutator valid games to work from; from scratch it rarely
  produces a well-formed `>` line.
- **`-dict`** is the highest-leverage flag for a structured text format.
- **`-max_len` and `-rss_limit_mb`** keep the unbounded-input memory growth from
  being reported as OOM findings, which are not in scope.
- **`-close_fd_mask=3`** silences the reader's own error messages.
- `QUACKLE_FUZZ` implies `QUACKLE_HARDEN_CONTAINERS`, and `Settings.cmake`
  promotes only the memory-relevant UBSan checks to fatal
  (`-fno-sanitize-recover=bounds,object-size,null,...`). Signed overflow stays
  recoverable on purpose, so it lands in the log instead of becoming a crasher.
  Do not reach for `-fno-sanitize-recover=undefined`, and do not enable
  `-fsanitize=integer`.
- **Fuzz the walk, not just the read.** The target walks the returned game
  (board, moves, players, spread) before freeing it, because two of the first
  four crashes found here fired in the walk rather than in the read. Keep it in
  step with `walkGame` in `test/testharness.cpp`.

For a crasher: minimize it with `-minimize_crash=1`, then commit it to
`test/positions/malformed/` so the corpus lever keeps it fixed.

Worth a second campaign eventually: a flexible alphabet loaded from `data/`
instead of the built-in English one, since the alphabet drives
`AlphabetParameters::encode` and so what every tile field can become.

## Known and deliberately unfixed

Out of scope by the test above; do not "fix" these without asking.

- A player's cumulative score can overflow an `int` given plays claiming ~2
  billion points each. Each field is validated; the accumulation is not. A
  branch in `Player::addToScore` would sit in a path the simulator runs millions
  of times, so prefer annotating that function
  (`__attribute__((no_sanitize("signed-integer-overflow")))`) over bounding it.
- `AlphabetParameters::encode` silently drops characters the alphabet cannot
  encode, so `RET@#$INAS` reads as the play `RET`. Required: it is how the `_`
  placeholder we write for an unknown rack is tolerated.
- Line length and file size are unbounded; memory is proportional to input.
- Report generation over a game with thousands of players is very slow, while
  reading the same file is not.
- `#title` with nothing after it takes `"#title"` as the title, because
  `QString::right` with a negative count returns the whole string.
- `BoardParameters::Deserialize` reads a width and height and then fills
  `m_letterMultipliers` to them, which are `QUACKLE_MAXIMUM_BOARD_SIZE` square.
  The only caller reads a `qUncompress`ed blob out of `QSettings` that the app
  itself wrote, and the Board Setup dialog offers no size outside the range, so
  an over-size board needs write access to the registry or the plist. Worth
  bounding the day a board arrives from a file.
