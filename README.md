# ![fBoggle](./fboggle2.svg)

A high-performance Fortran program and game with the aim to find every English word possible in a grid of $M \times N$ letters. This project is not affiliated with the original game, Fortran or its community, nor Netflix games. This logo was scrapped together in Inkscape in about 5 minutes.

This project exposes 2 user-facing executables

1. `fboggle` 
2. `bogglegame`

The first executable `fboggle` is simply a parallelised recursive depth-first search (rDFS). It will automatically find all words according to a dictionary This program is threaded using OpenMP, though unless you're doing extremely large grids ($N \sim O(10^{2})$) the performance impact will be minor.

To do the word search, a depth-first search is performed on the grid of letters. Each thread will start with an available tile and dynamically continue until every cell has been visited. Every possible combination is checked against a dictionary and if it is a match, the word is appended to a thread's copy of found words, and each thread keeps track of its own progress etc.

At the end, the final array of words is merged from all threads, and then the array is sorted alphabetically and deduped, the output is written into a file `found.txt`.

The second executable, `bogglegame` is a game application of Boggle written using [`raylib`](https://www.raylib.com/). The use of Fortran is made possible by the awesome [fortran-raylib](https://github.com/interkosmos/fortran-raylib) project by [@interkosmos](https://github.com/interkosmos). It will have complete mouse-only, keyboard-only and hybrid support soon.

## Building and Using

This project requires:

- OpenMP
- Fortran compiler with support for F2018 or later. This is currently pinned to `gfortran>=15, flang>=21, ifx>=2022.0`. Other compilers like `lfortran` may work but this is untested.
- `raylib>=6.x` if building `bogglegame`

It is preferred to build with `CMAKE>=3.27` or `CMAKE>=4.x` (tested with v4) though Makefile is supported (needs to be updated).

To build everything, in the project root, run

```sh
cmake -S . -B build -DCMAKE_BUILD_TYPE=Release
cmake --build build
export OMP_NUM_THREADS=N # set N to an integer
```
This will place all executables in the `bin/` directory.

To run `fboggle`:
```sh 
./fboggle <path/to/dictionary.txt> <path/to/params.txt>
```
Some default English dictionaries are provided in the `dictionary` folder:
- `words_alpha.txt` is from [dwyl/english-words](https://github.com/dwyl/english-words/blob/master/words_alpha.txt)
- `twl06.txt, sowpods.txt` is taken from [kamilmielnik/scrabble-dictionaries](https://github.com/kamilmielnik/scrabble-dictionaries/tree/master)

Running the game is as simple as `./bogglegame` in the directory where it exists.

## Docs

To build docs, run 
```sh
ford README.md
```
## Development

See ./CONTRIBUTING.md.

## Roadmap

- [ ] Comprehensive examples and stress tests/benchmarks
- [x] Support for multi-letter tiles such as `qu` like in the real game, but extended beyond just `qu`
- [ ] Improved output, e.g. showing the path in the grid alongside the word
- [ ] MPI/domain decomposition
- [ ] Raylib game
### MPI 
Pure threading has its limitations, e.g. due to overhead creating and destroying threads, and the fact for really large grids it will simply take a very long time to go through and finish the recursive depth first search. The solution and next milestone is to advance this rDFS from pure threaded to a hybrid message-passing/threaded implementation, using domain decomposition on the grid of letters.

### Raylib 
It will be possible and fun to turn this into a playable Boggle on desktop using [raylib-fortran](https://github.com/interkosmos/fortran-raylib) by @interkosmos, with full keyboard support. To do this will require minimum F2023 support and the latest compilers (I am already on gfortran 15 so this will be no issue). I plan to do this after MPI has been implemented to the rDFS.
