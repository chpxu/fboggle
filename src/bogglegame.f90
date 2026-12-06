module search_stuff
    use, intrinsic :: iso_c_binding, only: c_int
    use global_module, only: MAX_WORD_LENGTH, idp
    use default_module, only: DEFAULT_GRID_COLS, DEFAULT_GRID_ROWS
    implicit none
    private
    public :: found_count, tcount, merge_position, start_row, start_column, start_index, local_depth
    public :: tvisited, tword, twords
    integer(idp) :: found_count, tcount, merge_position, start_row, start_column, start_index, local_depth

    logical, allocatable :: tvisited(:, :)
    character(len=MAX_WORD_LENGTH) :: tword
    character(len=MAX_WORD_LENGTH), allocatable :: twords(:)

    integer(c_int), parameter, public :: sizes(2) = [DEFAULT_GRID_ROWS, DEFAULT_GRID_COLS]
end module

program BoggleGame
    use :: raylib
    use :: raylib_util
    use, intrinsic :: iso_c_binding, only: c_int, c_double
    use global_module
    use char_module
    use randgrid_module, only: generate_letter_grid
    use nghbr_module
    use tile_module
    use read_module, only: load_dictionary
    use message_module
    use search_module, only: confirm_found, word_search
    use screen_module
    use ui_module
    use words_module
    use search_stuff
    use default_module
    implicit none(type, external)
    ! Game variables
    integer(c_int), parameter :: dimen = 2
    character(len=max_tile_size), allocatable :: tile_array(:, :)
    integer(c_int) :: found_word_counter
    logical :: nghbr_map(product(sizes), product(sizes))
    character(len=MAX_WORD_LENGTH) :: user_word
    character(len=MAX_WORD_LENGTH), allocatable :: found_words_game(:)
    logical :: is_user_word_in_grid, already_found

    ! Raylib settings
    integer(kind(screen_state)) :: current_screen
    !! Screen state enum
    integer, parameter :: SCREEN_WIDTH = 800
    integer, parameter :: SCREEN_HEIGHT = 450
    real(c_float), parameter :: MARGIN_FRAC = 0.05
    real(c_float), parameter :: GAP_FRAC = 0.015
    real(c_double), parameter :: MESSAGE_DURATION = 1
    integer(c_int) :: win_w, win_h, i, j, k, n_selected
    integer(c_int) :: margin_x, margin_y, gap_x, gap_y
    integer(c_int) :: x, y, tile_w, tile_h, last_tile
    real(c_float) :: grid_w, grid_h
    character(len=max_input_length) :: dict_err_msg
    ! Settings screen
    type(input_box_type) :: file_input
    type(button_type) :: submit_settings_button
    ! Message toasts
    type(message_type) :: too_short_message, not_word_message, found_word_message, &
                          duplicate_word_message, dict_error_message

    ! Initialise raylib window and settings
    call set_config_flags(FLAG_MSAA_4X_HINT)
    call set_config_flags(FLAG_WINDOW_RESIZABLE)
    call init_window(SCREEN_WIDTH, SCREEN_HEIGHT, f_c_str('fBoggle'))
    call set_target_fps(60)

    ! Allocate arrays for the game
    allocate (all_tiles(product(sizes)))
    allocate (selected(product(sizes)))

    ! Initalise variables
    n_selected = 0
    dict_err_msg = ""
    selected = 0
    found_word_counter = 0
    grid_row = sizes(1)
    grid_col = sizes(2)
    last_tile = 0
    ! Load into settings screen
    current_screen = settings_screen
    ! Pre-generate grid by default in the background on the first pass
    call generate_letter_grid(int(dimen, idp), int(sizes, idp), int(max_tile_size, idp), tile_array)
    do i = 1, sizes(1)
        do j = 1, sizes(2)
            k = (i - 1)*sizes(2) + j
            all_tiles(k)%letters = to_upper(trim(tile_array(i, j)))
        end do
    end do
    call neighbour_lists(all_tiles, sizes(1), sizes(2), nghbr_map)
    ! Load the default dictionary from default_module.f90
    ! This allows the game to find words in the pre-generated grid and check for correctness
    call load_dictionary_and_words(tile_of_letters=tile_array, err_msg=dict_err_msg)

    ! At the start of the game, there are no duplicates nor words found,
    ! Set these flags to false, if you don't, the game will enter bugged state
    if (allocated(found_words_game)) deallocate (found_words_game)
    allocate (found_words_game(1:size(found_words)))
    found_words_game = ""
    is_user_word_in_grid = .false.
    already_found = .false.

    ! Load settings objects in the background
    call create_input_box(real(get_screen_width()/5), real(get_screen_height()/5), &
                          amax1(600.0, real(get_screen_width()/5)), 50.0_c_float, &
                          MAROON, LIGHTGRAY, 40, "Dictionary", file_input)
    call create_button(real(get_screen_width()/2), real(get_screen_height()*0.8), &
                       MAROON, LIGHTGRAY, BLUE, LIGHTGRAY, MAROON, BLACK, "Update Settings", 40, submit_settings_button)

    !! Game Window loop begins
    do while (.not. window_should_close())
        ! select case for screen state, use outside of drawing and inside drawing, per screen
        win_w = get_screen_width()
        win_h = get_screen_height()

        select case (current_screen)
        case (settings_screen)
            call set_exit_key(KEY_NULL)
            if (is_key_pressed(KEY_ESCAPE)) current_screen = gameplay_screen
            call init_button_interaction(submit_settings_button)
            call init_input_interaction(file_input)
            if (submit_settings_button%selected) then
                ! Update settings -> new dictionary and grid
                call generate_letter_grid(int(dimen, idp), int(sizes, idp), int(max_tile_size, idp), tile_array)
                do i = 1, sizes(1)
                    do j = 1, sizes(2)
                        k = (i - 1)*sizes(2) + j
                        all_tiles(k)%letters = to_upper(trim(tile_array(i, j)))
                    end do
                end do
                call neighbour_lists(all_tiles, sizes(1), sizes(2), nghbr_map)

                call load_dictionary_and_words(file_input%string, tile_array, dict_err_msg)

                call create_message(dict_error_message, trim(dict_err_msg), MESSAGE_DURATION, RED)
                ! Reset user's found words when settings is updated.
                ! Also means game state is preserved if settings aren't updated
                if (allocated(found_words_game)) deallocate (found_words_game)
                allocate (found_words_game(1:size(found_words)))
                found_words_game = ""
                is_user_word_in_grid = .false.
                already_found = .false.

            end if

        case (gameplay_screen)

            call set_exit_key(KEY_ESCAPE)
            if (is_key_pressed(KEY_S)) current_screen = settings_screen
            ! Margins and gaps scale with each dimension separately
            margin_x = nint(MARGIN_FRAC*win_w*0.8, c_int)
            margin_y = nint(MARGIN_FRAC*win_h*0.8, c_int)
            gap_x = nint(GAP_FRAC*win_w*0.8, c_int)
            gap_y = nint(GAP_FRAC*win_h*0.8, c_int)

            ! Whatever space remains is divided evenly among the tiles
            grid_w = real(win_w*0.8 - 2*margin_x - (sizes(1) - 1)*gap_x)
            grid_h = real(win_h*0.8 - 2*margin_y - (sizes(2) - 1)*gap_y)
            tile_w = max(1, int(grid_w/sizes(2), c_int))
            tile_h = max(1, int(grid_h/sizes(1), c_int))

            do i = 1, sizes(1)
                do j = 1, sizes(2)
                    k = (i - 1)*sizes(2) + j
                    x = margin_x + (i - 1)*(tile_w + gap_x)
                    y = margin_y + (j - 1)*(tile_h + gap_y)
                    all_tiles(k)%x = x
                    all_tiles(k)%y = y
                    all_tiles(k)%width = tile_w
                    all_tiles(k)%height = tile_h
                end do
            end do
            ! Tile behaviour
            do k = 1, product(sizes)
                if (.not. all_tiles(k)%selected) cycle
                ! Case 1: first tile of sequence
                if (all_tiles(k)%order == 0 .and. all(all_tiles%order == 0)) then
                    n_selected = 1
                    all_tiles(k)%order = n_selected
                    last_tile = k
                    selected(1) = k
                    ! Case 2: A previously selected cell, and if the next cell is nghbr
                else if (all_tiles(k)%order == 0 .and. nghbr_map(last_tile, k)) then
                    n_selected = n_selected + 1
                    all_tiles(k)%order = n_selected
                    last_tile = k
                    ! Store new tile in order
                    selected(n_selected) = k
                    ! Last cell undone
                else if (all_tiles(k)%order == last_tile) then
                    selected(n_selected:) = 0
                    n_selected = n_selected - 1
                    all_tiles(k)%order = 0
                    if (n_selected > 0) then
                        last_tile = findloc(all_tiles%order, n_selected, dim=1)
                    else
                        last_tile = 0
                        selected = 0
                        all_tiles%order = 0
                        n_selected = 0
                        last_tile = 0
                    end if
                    ! Default: reset all to unselected
                else
                    selected = 0
                    all_tiles%order = 0
                    n_selected = 0
                    last_tile = 0
                end if
            end do

            if (is_key_pressed(KEY_ENTER) .and. n_selected < MIN_WORD_LENGTH) then
                call create_message(too_short_message, "Words must be at least 3 letters long", MESSAGE_DURATION, RED)
                selected = 0
                all_tiles%order = 0
                n_selected = 0
                last_tile = 0
            end if

            if (is_key_pressed(KEY_ENTER) .and. n_selected >= MIN_WORD_LENGTH) then
                call form_word_from_tiles(selected, user_word)

                is_user_word_in_grid = confirm_found(user_word, found_words)
                if (found_word_counter > 0) &
                    already_found = any(found_words_game(1:found_word_counter) == user_word)
                if (.not. is_user_word_in_grid) then

                    call create_message(not_word_message, "This is not a word!", MESSAGE_DURATION, RED)
                else if (already_found) then
                    ! If it is a valid word AND it is already a word found by user
                    call create_message(duplicate_word_message, "You already found this word!", MESSAGE_DURATION, RED)
                else
                    ! If it is a valid word in the grid AND it is not in the array of found words (found_words_game)
                    found_word_counter = found_word_counter + 1
                    call create_message(found_word_message, "Nice! You found a word!", MESSAGE_DURATION, GREEN)
                    found_words_game(found_word_counter) = user_word

                end if

                selected = 0
                all_tiles%order = 0
                n_selected = 0
            end if

        end select

        !! Window drawing for each screen_state
        call begin_drawing()
        call clear_background(RAYWHITE)
        select case (current_screen)
        case (settings_screen)
            call draw_update_input(file_input)
            call draw_update_button(get_screen_width()*0.5, get_screen_height()*0.8, submit_settings_button)

            call draw_text(f_c_str("Press 'Update Settings' to start a new game with your updated settings."), &
                           int(submit_settings_button%rect%x), &
                           int(submit_settings_button%rect%y + submit_settings_button%rect%height + 20), 20, RED)

            call draw_text(f_c_str("Press ESC to go to gameplay without saving."), &
                           int(submit_settings_button%rect%x), &
                           int(submit_settings_button%rect%y + submit_settings_button%rect%height + 40), 20, RED)

            call draw_text(f_c_str("Press BACKSPACE to delete chars..."), int(file_input%rect%x), &
                           int(file_input%rect%y + file_input%rect%height + 40), 20, GRAY)
            call draw_text(f_c_str("Leave blank for default dictionary"), int(file_input%rect%x), &
                           int(file_input%rect%y + file_input%rect%height + 20), 20, GRAY)

        case (gameplay_screen)
            do k = 1, product(sizes)
                call draw_tile(all_tiles(k), LIGHTGRAY, BLACK)
            end do

            call draw_message(too_short_message)
            call draw_message(not_word_message)
            call draw_message(found_word_message)
            call draw_message(duplicate_word_message)
        end select
        call end_drawing()

    end do

    call close_window()

contains

    subroutine load_dictionary_and_words(filepath, tile_of_letters, err_msg)
        use search_stuff
        use global_module, only: dict_unit, dict_stat, dictionary, grid_row, grid_col, letter_grid, word_count, &
                                 MAX_WORD_LENGTH, MIN_WORD_LENGTH, filtered_dictionary
        use default_module, only: DEFAULT_GLOBAL_DICTIONARY
        use char_module, only: to_lower
        implicit none
        character(len=*), intent(in), optional :: filepath

        character(len=max_tile_size), intent(in) :: tile_of_letters(:, :)
        character(len=max_input_length), intent(out) :: err_msg
        character(len=MAX_WORD_LENGTH) :: trimmed
        integer :: word_length
        logical :: file_exists, use_default_dictionary, alpha

        use_default_dictionary = .true.
        ! ################### WORD SEARCH LOOP #############################
        ! Dictionary now loaded, so we call the word_search routine to find
        ! every word in a given grid, so it will be taken as the source of truth
        !file="dictionary/sowpods.txt"
        err_msg = ""
        ! Before loading a dictionary, there are no words!
        word_count = 0
        if (present(filepath)) then
            if (len(trim(filepath)) > 0) then
                inquire (file=trim(adjustl(filepath)), exist=file_exists)
                if (file_exists) then
                    use_default_dictionary = .false.
                else
                    write (err_msg, '(3A)') "Error loading dictionary file: ", &
                        trim(filepath), ". Reverting to default in dictionary/sowpods.txt."
                end if
            end if
        end if
        if (use_default_dictionary) then

            !call load_dictionary("dictionary/sowpods.txt", dict_unit, dict_stat)
            ! Load the default dictionary from  memory. This contains ALL valid words
            if (allocated(dictionary)) deallocate (dictionary)
            allocate (dictionary(size(DEFAULT_GLOBAL_DICTIONARY)))
            dictionary = DEFAULT_GLOBAL_DICTIONARY
        else

            call load_dictionary(trim(adjustl(filepath)), dict_unit, dict_stat)
        end if

        if (allocated(filtered_dictionary)) deallocate (filtered_dictionary)
        allocate (filtered_dictionary(size(dictionary)))

        do i = 1, size(dictionary)
            trimmed = to_lower(trim(adjustl(dictionary(i))))
            word_length = len_trim(trimmed)
            ! In Boggle, normally 3 letter words is the minimum
            if (word_length > MAX_WORD_LENGTH .or. word_length < MIN_WORD_LENGTH) cycle
            alpha = verify(trimmed(1:word_length), &
                           'abcdefghijklmnopqrstuvwxyz') == 0
            ! If this word for some reason has non-letters, skip,
            word_count = word_count + 1
            !  and what dicitionary did you get this from??
            if (.not. alpha) cycle
            filtered_dictionary(word_count) = trimmed(1:word_length)
        end do
        call shrink_words(filtered_dictionary, word_count)
        if (allocated(found_words)) deallocate (found_words)
        allocate (found_words(size(filtered_dictionary)*product(sizes)))

        letter_grid = to_lower(tile_of_letters)
        found_count = 0
        !$omp parallel  private(tvisited, local_depth, tword, twords, tcount, merge_position, start_row, start_column)
        allocate (tvisited(grid_row, grid_col))
        ! This seems like a reasonably high cap, since theoretical upper bound
        ! is that each thread cannot hold more than entire dictionary
        allocate (twords(size(filtered_dictionary)))
        tvisited = .false.
        tword = " "
        tcount = 0

        local_depth = 1
        ! Do word search
        !$omp do schedule(dynamic)
        do start_index = 1, grid_col*grid_row
            start_row = (start_index - 1)/int(grid_row, idp) + 1
            start_column = mod(start_index - 1, int(grid_col, idp)) + 1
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
        call shrink_words(found_words, found_count)
        print '(/1x, A, I10, A)', 'Found ', found_count, ' word(s):'
        !do i = 1, size(found_words)
        !    print *, "found_word: ", found_words(i)
        !end do

    end subroutine load_dictionary_and_words
end program BoggleGame
