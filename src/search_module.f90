! -----------------------------------------------------------------------------
! $Id$
! -----------------------------------------------------------------------------
! search_module
! -----------------------------------------------------------------------------
!!  NAME
!!   nghbr_module
!!  PURPOSE
!!    Holds variables and procedures to do with searching for words
!!    And confirming their validity
!!  USES
!!   intrinsic :: iso_c_binding
!!  AUTHOR
!!   chpxu
!!  CREATION DATE
!!   04/12/2026
!!  MODIFICATION HISTORY
module search_module
    use global_module
    use char_module, only: lower_bound
    implicit none
    private
    public :: word_search, confirm_found
contains
! -------------------------------------------------------------------
    ! subroutine word_search
    ! -------------------------------------------------------------------
  !!  NAME
  !!   read_params - finds words in a letter grid
  !!  USAGE
  !!    read_params(filename, grid_size, letter_grid)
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
  !!   character(len=256), intent(in) :: row, column, depth - holds information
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
    recursive subroutine word_search(row, column, depth, &
                                     current_word, visited, local_words, local_count)

        use global_module, only: filtered_dictionary, word_count, MAX_WORD_LENGTH, MIN_WORD_LENGTH, &
                                 idp, grid_row, grid_col
        use words_module, only: append_words_local
        implicit none
        integer(idp), intent(in) :: row, column, depth
        character(len=MAX_WORD_LENGTH), intent(inout) :: current_word
        character(len=MAX_WORD_LENGTH), allocatable, intent(inout) :: local_words(:)
        logical, intent(inout) :: visited(:, :)
        integer(idp), intent(inout) :: local_count

        ! Local variables
        integer(idp) :: row_offset, column_offset, next_row, next_column, first_match, num_letters
        character(len=MAX_WORD_LENGTH) :: prefix
        ! TODO: Doesn't work for multi letter tiles
        num_letters = len(letter_grid(row, column))
        current_word(depth:depth) = letter_grid(row, column)
        prefix = current_word(1:depth)
        first_match = lower_bound(prefix, word_count, filtered_dictionary)
        !print *, first_match, depth, prefix
        if (first_match > word_count) return
        if (filtered_dictionary(first_match) (1:depth) /= prefix(1:depth)) return

        visited(row, column) = .true.
        if (depth >= MIN_WORD_LENGTH .and. filtered_dictionary(first_match) == prefix) then
            call append_words_local(local_words, local_count, prefix)
        end if ! word found then append

        if (depth < MAX_WORD_LENGTH) then
            do row_offset = -1, 1
                do column_offset = -1, 1
                    if (row_offset == 0 .and. column_offset == 0) cycle
                    next_row = row + row_offset
                    next_column = column + column_offset
                    ! If out-of-bounds or visited then skip
                    if (next_row < 1 .or. next_row > grid_row) cycle
                    if (next_column < 1 .or. next_column > grid_col) cycle
                    if (visited(next_row, next_column)) cycle
                    call word_search(next_row, next_column, depth + 1, current_word, &
                                     visited, local_words, local_count)
                end do ! column_offset
            end do ! row_offset
        end if ! depth <MAX_WORD_LENGTH
        visited(row, column) = .false.
        current_word(depth:depth) = ""
    end subroutine word_search
    function confirm_found(word, dictionary_array) result(found)
        implicit none
        character(len=*), intent(in) :: word, dictionary_array(:)
        logical :: found
        found = .false.
        if (any(trim(adjustl(word)) .eq. dictionary_array)) &
            found = .true.
    end function confirm_found
end module search_module
