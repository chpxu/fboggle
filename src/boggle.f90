program Boggle
    use global_module
    use read_module
    use char_module
    use words_module
    use search_module, only: word_search
    implicit none
    character(len=256) :: dictionary_file, params_file, output_file
    character(len=MAX_WORD_LENGTH) :: tword
    character(len=MAX_WORD_LENGTH), allocatable :: twords(:)
    integer(idp) :: outputios, outputunit
    integer(idp) :: found_count, tcount, merge_position, start_row, start_column, start_index, local_depth
    integer(idp) :: i
    integer(idp) :: dict_unit, dict_ios, param_unit, param_ios

    logical, allocatable :: tvisited(:, :)

    dict_unit = 1
    param_unit = 2
    dictionary_file = 'dictionary.txt'
    if (command_argument_count() >= 1) then
        call get_command_argument(1, dictionary_file)
    end if
    call load_dictionary(dictionary_file, dict_unit, dict_ios)
    ! For parameters, default to params.txt, otherwise load user-supplied file params_file
    params_file = 'params.txt'
    if (command_argument_count() >= 2) then
        call get_command_argument(2, params_file)
    end if
    call read_params(params_file, param_unit, param_ios)
    allocate (found_words(size(dictionary)*grid_size))
    found_count = 0
    grid_row = grid_size
    grid_col = grid_size

    !$omp parallel private(tvisited, tword, twords, tcount,local_depth, merge_position, start_row, start_column)
    allocate (tvisited(grid_size, grid_size))
    ! This seems like a reasonably high cap
    allocate (twords(200))
    tvisited = .false.
    tword = " "
    tcount = 0

    local_depth = 1
    ! Do word search
    !$omp do schedule(dynamic)
    do start_index = 1, grid_size*grid_size
        start_row = (start_index - 1)/grid_size + 1
        start_column = mod(start_index - 1, grid_size) + 1
        call word_search(start_row, start_column, local_depth, tword, &
                         tvisited, twords, tcount)
    end do
    !$omp end do

    ! Search done, merge words and remove duplicates
    !$omp critical (merge_results)
    do merge_position = 1, tcount
        call append_words_local(found_words, found_count, twords(merge_position))
    end do
    !$omp end critical (merge_results)
    deallocate (tvisited)
    deallocate (twords)
    !$omp end parallel
    call sort_found_words(found_words, found_count)
    call remove_duplicates(found_words, found_count)
    print '(/1x, A, I10, A)', 'Found ', found_count, ' word(s):'
    output_file = "found.txt"
    open (newunit=outputunit, file=output_file, status='replace', action='write', iostat=outputios)
    if (outputios /= 0) stop "Error writing to output file"
    do i = 1, found_count
        write (outputunit, '(A)') trim(found_words(i))
    end do
    close (outputunit)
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
    !recursive subroutine word_search(row, column, depth, &
    !                                 current_word, visited, local_words, local_count)

    !   use global_module, only: dictionary, word_count, MAX_WORD_LENGTH, MIN_WORD_LENGTH, idp
    !   implicit none
    !   integer(idp), intent(in) :: row, column, depth
    !   character(len=MAX_WORD_LENGTH), intent(inout) :: current_word
    !   character(len=MAX_WORD_LENGTH), allocatable, intent(inout) :: local_words(:)
    !   logical, intent(inout) :: visited(:, :)
    !   integer(idp), intent(inout) :: local_count

    !   ! Local variables
    !   integer(idp) :: row_offset, column_offset, next_row, next_column, first_match
    !   character(len=MAX_WORD_LENGTH) :: prefix

    !   current_word(depth:depth) = letter_grid(row, column)
    !   prefix = current_word(1:depth)
    !   first_match = lower_bound(prefix, word_count, dictionary)
    !   !print *, first_match, depth, prefix
    !   if (first_match > word_count) return
    !   if (dictionary(first_match) (1:depth) /= prefix(1:depth)) return

    !   visited(row, column) = .true.
    !   if (depth >= MIN_WORD_LENGTH .and. dictionary(first_match) == prefix) then
    !      call append_words_local(local_words, local_count, prefix)
    !   end if ! word found then append

    !   if (depth < MAX_WORD_LENGTH) then
    !      do row_offset = -1, 1
    !         do column_offset = -1, 1
    !            if (row_offset == 0 .and. column_offset == 0) cycle
    !            next_row = row + row_offset
    !            next_column = column + column_offset
    !            ! If out-of-bounds or visited then skip
    !            if (next_row < 1 .or. next_row > grid_size) cycle
    !            if (next_column < 1 .or. next_column > grid_size) cycle
    !            if (visited(next_row, next_column)) cycle
    !            call word_search(next_row, next_column, depth + 1, current_word, &
    !                             visited, local_words, local_count)
    !         end do ! column_offset
    !      end do ! row_offset
    !   end if ! depth <MAX_WORD_LENGTH
    !   visited(row, column) = .false.
    !   current_word(depth:depth) = ""
    !end subroutine word_search
end program Boggle
