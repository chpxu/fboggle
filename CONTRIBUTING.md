# Development

Thanks for wanting to contribute to this little silly project of mine. I am always looking for improvements particularly for speed, efficiency, and code quality.


To build in Debug mode with CMake, run:

```sh 
cmake -S . -B build -DCMAKE_BUILD_TYPE=Debug
cmake --build build
```

## Developing on NixOS
I normally develop this project on NixOS. The flake and nix files provided are part of my [devflake](https://github.com/chpxu/development-flake) template. Importantly, this project is based off `direnv`. This exposes a `fortran` devShell which provides an isolated development environment with all the executables and libraries linked. It also provides some helper commands to make building easier, see `./nix/languages/fortran/default.nix` for these commands.

Once you are in the devshell (`nix develop .#fortran`), simply run your favourite editor with the appropriate `direnv` extension and open the folder! If you are using a terminal/modal editor like (n)vim, emacs, fresh etc., I tend to run the executable inside the devshell so that the extensions are guaranteed to pick up the envvars.

## Developing on non-NixOS

The formatters and linters for non-nix stuff can be found inside `flake.nix`, including the settings I use. Importantly:
- fortls
- fprettify
- cmake-format
- cmake-lint

Linting is done with `fortls`. Formatting is done with [fprettify](https://github.com/fortran-lang/fprettify). Create a Python `venv` via your preferred method, and then run
```
[uv] pip install fprettify fortls 
```
You should only need to install them if you don't have extension copies.

## Style guide 

Every procedure MUST have `implicit none` at the beginning, after all the `use` statements to prevent nasty stuff. All code should be written in snake_case. Global _constants_ may be written in `PURE_CAPS` but note Fortran variables are case-insensitive so `PURE_CAPS` is the same variable as `pure_caps`.

### Blocks 
The end of every block such as `module/end module`, `subroutine/end subroutine` etc. MUST have the procedure name appended, e.g.:

```fortran 
subroutine blah()

end subroutine blah ! blah is needed!
```

For unnamed constructs e.g. `do/end do, if/end if`, a comment may be appended that describes the variable/statement being iterated/tested for. This is necessary for nested constructs and optional otherwise.

### Comments 

Inline comments should be used where logic is a bit complicated but otherwise used sparingly. The code should be written with appropriately named variables, constructs, procedures and so on. 
Specific constructs/procedures obey other comment rules, see the rest of this document.


### Modules 

Files which contribute _only_ modules should be appended with `_module_` in its filename, e.g. `test_module.f90` and not `test.f90`. This makes it blazingly clear that the code here exposes procedures instead of running code. Files without this suffix are assumed to contain `program` construct. New module files should be entered into `src/CMakeLists.txt` as appropriate.

### Documentation

Every procedure should be well-documented, with modules and intents made explicit - see `src` for examples. 

Every `module` file should begin with the following comment block 
```fortran
!> -----------------------------------------------------------------------------
!> MODULENAME_module
!> -----------------------------------------------------------------------------
!!  NAME
!!   MODULENAME_module
!!  PURPOSE
!!   DESCRIBE MODULE HERE
!!  USES
!!   ALL IMPORTS GO HERE
!!  AUTHOR
!!   AUTHOR
!!  CREATION DATE
!!   DATE IN DD/MM/YYYY FORMAT
!!  MODIFICATION HISTORY
!!   DD/MM/YYY AUTHOR: MODIFICATION
```

Every procedure, e.g. `subroutine/function` should also have a similar looking block. This should go directly before the declaration. Template:

```fortran 
    !> -------------------------------------------------------------------
    !> subroutine/function procedure_name
    !> -------------------------------------------------------------------
    !!  NAME
    !!   wo - finds words in a letter grid
    !!  USAGE
    !!    procedure_name(arguments)
    !!  PURPOSE
    !!     Uses a recursive depth-first search to find words.
    !!     Given a starting letter, it extends it by one letter at a time
    !!        via its neighbours
    !!    It searches its neighbours, and compares current_word to the dictionary
    !!    If the current string of letters cannot be matched to a substring in the
    !!        dictionary, it terminates.
    !!    Example: no words begin with 'qx', so the DFS immediately terminates on all branches
    !!    Example: 'ca', many words begin with 'ca', e.g. 'can', 'cat', 'cant' etc, so the DFS
    !!              continues
    !!  INPUTS
    !!  character(len=256), intent(in) :: row, column, depth - holds information
    !!      about the current letter and how far the search has gone
    !!  character(len=MAX_WORD_LENGTH), intent(inout) :: current_word
    !!  logical, intent(inout) :: visited(:,:) - whether a cell has been visited
    !!      the current search, as we cannot double back
    !!  character(len=MAX_WORD_LENGTH), intent(inout) :: local_words(:)
    !!    A thread's store of words it has found
    !!  USES
    !!    intrinsic, iso_fortran_env, idp => int64
    !!    global_module, only: dictionary, word_count, MAX_WORD_LENGTH, MIN_WORD_LENGTH
    !!  AUTHOR
    !!   chpxu
    !!  CREATION DATE
    !!   21/11/2026
    !!  MODIFICATION HISTORY
    !!   23/11/2026 chpxu: iso_fortran_env int64
```

This project's documentation is built with [FORD](https://forddocs.readthedocs.io/en/stable/index.html). FORD can be run directly with `uvx`:

```sh
uvx ford --exclude src/default_module.f90  README.md
```

If using nix/NixOS, this command is automatically exposed in the `python` devshell; first run `nix develop .#python` in the project root. Then run the `doc` command which is an alias to this command.

Currently, documentation and formatting is being migrated to use FORD.

Note: `src/default_module.f90` is an auto-generated file, which is basically all UK English words for Scrabble, so it is excluded from documentation as it is useless. 
