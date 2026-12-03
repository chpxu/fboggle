# fBoggle

A Fortran program which finds every English word possible in a grid of $N \times N$ letters. It is basically an automatic version of Boggle and is not affiliated with Boggle or Netflix.

This program is threaded using OpenMP, though unless you're doing extremely large grids the performance impact will be minor.

To do the word search, a depth-first search is performed on the grid of letters. Each thread will start with an available tile and dynamically continue until every cell has been visited. Every possible combination is checked against a dictionary and if it is a match, the word is appended to a thread's copy of found words, and each thread keeps track of its own progress etc.

At the end, the final array of words is merged from all threads, and then the array is sorted alphabetically and deduped, the output is written into a file `found.txt`.


## Building and Using

This project requires:

- OpenMP
- Fortran compiler (gfortran, ifx/ifort). Tested on F2008 standard.

It is preferred to build with `CMAKE>=3.27` or `CMAKE>=4.x` (tested with v4) though Makefile is supported. In the project root, run

```sh
cmake -S . -B build -DCMAKE_BUILD_TYPE=Release
cmake --build build
export OMP_NUM_THREADS=N # set N to an integer
./bin/fboggle <path/to/dictionary.txt> <path/to/params.txt>
```

Some default English dictionaries are provided in the `dictionary` folder:
- `words_alpha.txt` is from [dwyl/english-words](https://github.com/dwyl/english-words/blob/master/words_alpha.txt)
- `twl06.txt, sowpods.txt` is taken from [kamilmielnik/scrabble-dictionaries](https://github.com/kamilmielnik/scrabble-dictionaries/tree/master)

## Development

```sh 
cmake -S . -B build -DCMAKE_BUILD_TYPE=Debug
```

### Style guide 

Every procedure should be well-documented, with modules, inputs and outputs made explicit - see `src/boggle.f90` for examples. Every `end` line should end with the procedure name and `if/do` blocks should be documented if nested.

Linting is done with `fortls`. Formatting is done with [fprettify](https://github.com/fortran-lang/fprettify). Create a Python `venv` via your preferred method, and then run
```
[uv] pip install fprettify fortls 
```

Then set up your preferred editor with the Modern Fortran extension or equivalent, and you should be good to go!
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
