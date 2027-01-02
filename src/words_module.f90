!> -----------------------------------------------------------------------------
!> words_module
!> -----------------------------------------------------------------------------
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
    public :: points_len3, points_len4, points_len5, points_len6, points_len7, points_len8
    !> Points for words
    enum, bind(c)
        ! 3 or 4  letter words
        enumerator :: points_len3 = 1
        enumerator :: points_len4 = 1
        enumerator :: points_len5 = 2
        enumerator :: points_len6 = 3
        enumerator :: points_len7 = 5
        ! 8-letter or longer
        enumerator :: points_len8 = 10
    end enum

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
    !> -------------------------------------------------------------------
    !> function assign_points
    !> -------------------------------------------------------------------
  !!  NAME
  !!   assign_points
  !!  USAGE
  !!    assign_points(word) or assign_points([array of words])A
  !!  PURPOSE
  !!    Given a word (sequence of tiles), calculate the number of points it should receive for the game
  !!    Note, it would be easier and more performant to simply have a running total,
  !!      however it will be useful to keep track of points per word, hence elemental
  !!  INPUTS
  !!    character, intent(in) :: word
  !!  AUTHOR
  !!   chpxu
  !!  CREATION DATE
  !!   22/12/2026
  !!  MODIFICATION HISTORY

    elemental function assign_points(word) result(points)
        use global_module, only: MAX_WORD_LENGTH
        implicit none

        character(len=MAX_WORD_LENGTH), intent(in) :: word
        ! Local variables
        integer(idp) :: word_length, points

        word_length = len_trim(word)
        if (word_length < 3) then
            points = 0
        else if (word_length == 3) then
            points = points_len3
        else if (word_length == 4) then
            points = points_len4
        else if (word_length == 5) then
            points = points_len5
        else if (word_length == 6) then
            points = points_len6
        else if (word_length == 7) then
            points = points_len7
        else if (word_length >= 8) then
            points = points_len8
        end if

    end function assign_points

end module words_module
