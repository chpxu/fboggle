! -----------------------------------------------------------------------------
! $Id$
! -----------------------------------------------------------------------------
! words_module
! -----------------------------------------------------------------------------
!!  NAME
!!   words_module
!!  PURPOSE
!!   Subroutines to perform manipulation on word arrays
!!  USES
!!   global
!!  AUTHOR
!!   chpxu
!!  CREATION DATE
!!   02/12/2026
!!  MODIFICATION HISTORY
module words_module
    use global_module, only: idp, MAX_WORD_LENGTH
    implicit none
    private
    public :: append_words_local, remove_duplicates, sort_found_words, shrink_words
contains

    ! -------------------------------------------------------------------
    ! subroutine append_words_local
    ! -------------------------------------------------------------------
  !!  NAME
  !!    append_words_local
  !!  USAGE
  !!    append_words_local(words, local_word_count, candidate)
  !!  PURPOSE
  !!    Appends word 'candidate' to array 'words' and updates local_word_count.
  !!    This is called per-thread.
  !!  INPUTS
  !!    character(len=MAX_WORD_LENGTH), allocatable, intent(inout) :: words(:)
  !!        Array of words (thread private copy)
  !!    integer, intent(inout) :: local_word_count
  !!         Number of words (thread private copy)
  !!    character(len=*), intent(in) :: candidate
  !!        Word to add to array
  !!  USES
  !!    iso_fortran_env, idp => int64
  !!    global_module, only: MAX_WORD_LENGTH
  !!  AUTHOR
  !!   chpxu
  !!  CREATION DATE
  !!   22/11/2026
  !!  MODIFICATION HISTORY
  !!   23/11/2026 chpxu: iso_fortran_env int64
    recursive subroutine append_words_local(words, local_word_count, candidate)
        implicit none
        character(len=MAX_WORD_LENGTH), intent(inout) :: words(:)
        integer(idp), intent(inout) :: local_word_count
        character(len=*), intent(in) :: candidate

        ! Local variables
        !character(len=MAX_WORD_LENGTH), allocatable :: resized_word_list(:)
        !if (local_word_count == size(words)) then
        !    allocate (resized_word_list(1+size(words)))
        !    resized_word_list(1:local_word_count) = words
        !    call move_alloc(words, resized_word_list)
        !end if
        local_word_count = local_word_count + 1
        words(local_word_count) = candidate
    end subroutine append_words_local

    ! -------------------------------------------------------------------
    ! subroutine sort_found_words
    ! -------------------------------------------------------------------
  !!  NAME
  !!   sort_found_words
  !!  USAGE
  !!    sort_found_words(words, found_word_count)
  !!  PURPOSE
  !!   Sorts array of string alphabetically using binary search
  !!  INPUTS
  !!   character(len=*), intent(inout) :: words(:)
  !!      Array of words to sort alphabetically
  !!   integer, intent(in) :: found_word_count
  !!      Total number of words found (including duplicates)
  !!  USES
  !!   global_module, only: word_count - total found word count
  !!  AUTHOR
  !!   chpxu
  !!  CREATION DATE
  !!   22/11/2026
  !!  MODIFICATION HISTORY
    subroutine sort_found_words(words, found_word_count)
        implicit none
        character(len=*), intent(inout) :: words(:)
        integer(idp), intent(in) :: found_word_count

        ! Local variables
        character(len=MAX_WORD_LENGTH) :: temp_word
        integer(idp) :: gap, inner_position, outer_position

        gap = found_word_count/2
        do while (gap > 0)
            do outer_position = gap + 1, found_word_count
                temp_word = words(outer_position)
                inner_position = outer_position
                do while (inner_position > gap)
                    if (words(inner_position - gap) <= temp_word) exit
                    words(inner_position) = words(inner_position - gap)
                    inner_position = inner_position - gap
                end do
                words(inner_position) = temp_word
            end do
            gap = gap/2
        end do
    end subroutine sort_found_words
    ! -------------------------------------------------------------------
    ! subroutine remove_duplicates
    ! -------------------------------------------------------------------
  !!  NAME
  !!   remove_duplicates
  !!  USAGE
  !!    remove_duplicates(words, word_count)
  !!  PURPOSE
  !!    Remove duplicate string entries from an array
  !!  INPUTS
  !!   character(len=*), intent(inout) :: words(:)
  !!      Array of words to dedupe
  !!   character(len=*), intent(inout) :: word_count
  !!      Number of (unique) words, which will be mutated from input
  !!  AUTHOR
  !!   chpxu
  !!  CREATION DATE
  !!   22/11/2026
  !!  MODIFICATION HISTORY
  !!   23/11/2026 chpxu: Return if word_count is <2
    subroutine remove_duplicates(words, found_word_count)

        implicit none
        character(len=*), intent(inout) :: words(:)
        integer(idp), intent(inout) :: found_word_count

        ! Local variables
        integer(idp) :: position, nunique
        if (found_word_count < 2) return
        nunique = 1
        do position = 1, found_word_count
            if (words(position) /= words(nunique)) then
                nunique = nunique + 1
                words(nunique) = words(position)
            end if
        end do
        found_word_count = nunique
    end subroutine remove_duplicates
    ! -------------------------------------------------------------------
    ! subroutine shrink_words
    ! -------------------------------------------------------------------
  !!  NAME
  !!   shrink_words
  !!  USAGE
  !!    shrink_words(words, n)
  !!  PURPOSE
  !!    Use move_alloc to reduce the size of an array.
  !!    This is needed because found_words, t_words are purposefully
  !!      overallocated to account for duplicates. However the final
  !!      word count is deduplicated so we can free memory like this
  !!  INPUTS
  !!   character(len=MAX_WORD_LENGTH), allocatable, intent(inout) :: words(:)
  !!      - array to shrink
  !!    integer(idp), intent(in) :: n#
  !!      - size to shrink to
  !!  AUTHOR
  !!   chpxu
  !!  CREATION DATE
  !!   05/12/2026
  !!  MODIFICATION HISTORY
    subroutine shrink_words(words, n)
        implicit none
        character(len=MAX_WORD_LENGTH), allocatable, intent(inout) :: words(:)
        integer(idp), intent(in) :: n

        character(len=MAX_WORD_LENGTH), allocatable :: tmp(:)

        if (.not. allocated(words)) return
        if (n >= size(words)) return

        allocate (tmp(n))
        if (n > 0) tmp = words(1:n)
        call move_alloc(tmp, words)
    end subroutine shrink_words
end module words_module
