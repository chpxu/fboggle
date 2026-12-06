! -----------------------------------------------------------------------------
! $Id$
! -----------------------------------------------------------------------------
! read_module
! -----------------------------------------------------------------------------
!!  NAME
!!   read_module - contains all routines needed to read and analyse Boggle data
!!  PURPOSE
!!   Processes dictionaries and Boggle parameters
!!  USES
!!   global
!!  AUTHOR
!!   chpxu
!!  CREATION DATE
!!   27/11/2026
!!  MODIFICATION HISTORY
!!   02/12/2026 chpxu: io variables per subroutine
module read_module

    use global_module, only: letter_grid, grid_size, tile_len, MAX_WORD_LENGTH, &
                             MIN_WORD_LENGTH, dictionary, word_count, error_unit, idp, rdp
    use char_module, only: to_lower
    implicit none
    private
    public :: load_dictionary, read_params
contains
    ! -------------------------------------------------------------------
    ! subroutine load_dictionary
    ! -------------------------------------------------------------------
  !!  NAME
  !!   load_dictionary - Read in a file containing words
  !!  USAGE
  !!    load_dictionary(filename)
  !!  PURPOSE
  !!    Loads in a file to use as a dictionary. The file should be letters-only,
  !!      and be individual words on a newline
  !!  INPUTS
  !!  character(len=*), intent(in) :: filename
  !!    Path to file containing dictionary
  !!  USES
  !!    global, only: dictionary, word_count
  !!  AUTHOR
  !!   chpxu
  !!  CREATION DATE
  !!   21/11/2026
  !!  MODIFICATION HISTORY
  !!   27/11/2026 chpxu: move to read_module.f90
    subroutine load_dictionary(filename, dict_unit, dict_stat)

        implicit none

        character(len=*), intent(in) :: filename
        integer(idp), intent(inout) :: dict_unit
        integer(idp), intent(inout) :: dict_stat

        ! Local variables

        character(len=MAX_WORD_LENGTH), allocatable :: temp_dictionary(:)
        character(len=256) :: raw_word, trimmed, dict_msg
        integer(idp) :: word_length, line_count
        logical :: alpha

   open (newunit=dict_unit, file=trim(adjustl(filename)), status="old", action="read", iostat=dict_stat, iomsg=dict_msg)
        if (dict_stat /= 0) then
            print '(/2x, A)', 'Cannot open dictionary file: '
            print '(A)', trim(dict_msg)
            !call abort
        end if
        ! Read file twice: once to set word_count and second to store words
        ! dictionary file assumed one word per line, letters only
        word_count = 0
        line_count = 0
        do
            read (dict_unit, *, iostat=dict_stat) raw_word
            if (dict_stat /= 0) exit
            line_count = line_count + 1
        end do
        rewind (dict_unit)
        raw_word = ""
        if (allocated(dictionary)) deallocate (dictionary)
        if (allocated(temp_dictionary)) deallocate (temp_dictionary)
        allocate (temp_dictionary(line_count))
        do
            read (dict_unit, *, iostat=dict_stat) raw_word
            if (dict_stat /= 0) exit
            trimmed = to_lower(adjustl(raw_word))
            word_length = len_trim(trimmed)
            ! In Boggle, normally 3 letter words is the minimum
            if (word_length > MAX_WORD_LENGTH .or. word_length < MIN_WORD_LENGTH) cycle
            alpha = verify(trimmed(1:word_length), &
                           'abcdefghijklmnopqrstuvwxyz') == 0
            ! If this word for some reason has non-letters, skip,
            word_count = word_count + 1
            !  and what dicitionary did you get this from??
            if (.not. alpha) cycle
            temp_dictionary(word_count) = trimmed(1:word_length)
        end do
        allocate (dictionary(word_count))
        dictionary = temp_dictionary(1:word_count)
        close (dict_unit)
    end subroutine load_dictionary

    ! -------------------------------------------------------------------
    ! subroutine read_params
    ! -------------------------------------------------------------------
  !!  NAME
  !!   read_params - reads Boggle parameters
  !!  USAGE
  !!    read_params(filename, grid_size, letter_grid)
  !!  PURPOSE
  !!   Reads a file which contains the letter parameters needed to run Boggle.
  !!   The file is structured as so:
  !!    <int>  ! grid_size
  !!    <int>  ! max letters per tile
  !!    a b c d  ! grid_size entries
  !!    a b c d  ! grid_size entries
  !!    a b c d  ! grid_size entries
  !!    a b c d  ! grid_size entries
  !!    where a b c d are letters of the alphabet. The letters MUST be space-separated.
  !!    Any tile may contain multiple letters, so
  !!    a b qu d
  !!    a b c d
  !!    a b c d
  !!    is b c d
  !!    is also a valid 4x4 grid
  !!    Capitals and non-capitals are allowed, though all will be converted to lowercase
  !!  INPUTS
  !!   character(len=256), intent(in) :: filename
  !!  AUTHOR
  !!   chpxu
  !!  CREATION DATE
  !!   21/11/2026
  !!  MODIFICATION HISTORY
  !!   23/11/2026 chpxu: Correctly interpret grid_size and close iounit;
  !!   24/11/2026 chpxu: Allow multi-letter tiles and introduce error_unit
  !!   27/11/2026 chpxu: move to read_module.f90
    subroutine read_params(filename, param_unit, param_stat)
        implicit none
        character(len=256), intent(in) :: filename
        integer(idp), intent(inout) :: param_unit
        integer(idp), intent(inout) :: param_stat

        integer(idp) :: row_index, column_index
        ! This param_unit is params.txt
        ! First number: grid_size, then letter grid
        open (newunit=param_unit, file=filename, status="old", action="read", iostat=param_stat)
        if (param_stat /= 0) call abort
        read (param_unit, *, iostat=param_stat) grid_size
        if (grid_size <= 1) stop "Grid size cannot be 1 or smaller"
        if (allocated(letter_grid)) deallocate (letter_grid)
        read (param_unit, *, iostat=param_stat) tile_len
        if (tile_len < 1) then
            write (error_unit, *) "read_params: minimum 1 letter per tile"
        end if ! if not min 1 letter per tile
        if (tile_len > MAX_WORD_LENGTH - 1) then
 write (error_unit, '(A,I10)') "read_params: maximum number of letters per tile must be less than ", MAX_WORD_LENGTH - 1
            stop 1
        end if ! if tile_len per word too long

        allocate (character(len=tile_len) :: letter_grid(grid_size, grid_size))
        do row_index = 1, grid_size
            read (param_unit, *, iostat=param_stat) letter_grid(row_index, :)
            if (param_stat /= 0) then
                write (error_unit, *) 'Grid row supplied shorter than grid_size.'
                stop 1
            end if ! if not enough letters
        end do ! row_index, initially fill letter_grid
        do row_index = 1, grid_size
            do column_index = 1, grid_size
                letter_grid(row_index, column_index) = to_lower(letter_grid(row_index, column_index))
            end do
        end do ! end do to_lower
        close (param_unit)
    end subroutine read_params
end module read_module
