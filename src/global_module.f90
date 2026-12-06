! -----------------------------------------------------------------------------
! $Id$
! -----------------------------------------------------------------------------
! global_module
! -----------------------------------------------------------------------------
!!  NAME
!!   global_module
!!  PURPOSE
!!   All parameters and variables to be shared across procedures
!!  USES
!!   intrinsic :: iso_fortran_env
!!  AUTHOR
!!   chpxu
!!  CREATION DATE
!!   27/11/2026
!!  MODIFICATION HISTORY
!!   02/12/2026 chpxu: proper declaration of variables
!!   04/12/2026 chpxu: temp declaration of max_tile_size
module global_module
    use, intrinsic :: iso_fortran_env, only: error_unit, real64, int64
    use, intrinsic :: iso_c_binding, only: c_int
    implicit none
    ! module exports
    private
    public :: idp, rdp, error_unit
    public :: MAX_WORD_LENGTH, MIN_WORD_LENGTH
    public :: path_to_dictionary
    public :: dictionary, letter_grid, grid_size, word_count, tile_len, filtered_dictionary
    public :: grid_col, grid_row
    public :: found_words, found_words_game, max_tile_size, all_words_in_grid, dimen, tile_array
    public :: is_user_word_in_grid, already_found
    public :: dict_stat, dict_unit
    ! Define module exports
    integer, parameter :: idp = int64
    integer, parameter :: rdp = real64
    ! Params
    integer(idp), parameter :: MAX_WORD_LENGTH = 32
    integer(idp), parameter :: MIN_WORD_LENGTH = 3

    integer(c_int), parameter :: max_tile_size = 1
    integer(c_int), parameter :: dimen = 2
    ! Dictionary and words
    character(len=1024) :: path_to_dictionary
    character(len=MAX_WORD_LENGTH), allocatable :: dictionary(:)
    character(len=MAX_WORD_LENGTH), allocatable :: filtered_dictionary(:)
    ! Valid words in a dictionary
    character(len=MAX_WORD_LENGTH), allocatable :: found_words(:)
    ! Valid words found by the user
    character(len=MAX_WORD_LENGTH), allocatable :: found_words_game(:)
    ! Letter grid for word search
    character(len=:), allocatable :: letter_grid(:, :)
    ! tile_array for the game facing side - letter_grid is copied into tile_array
    character(len=max_tile_size), allocatable :: tile_array(:, :)
    ! Valid words in a grid
    character(len=MAX_WORD_LENGTH), allocatable :: all_words_in_grid(:)

    logical :: is_user_word_in_grid, already_found
    integer(idp) :: dict_stat, dict_unit
    integer(idp) :: grid_size, grid_col, grid_row, tile_len, word_count
end module global_module

