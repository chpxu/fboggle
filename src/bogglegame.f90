module search_stuff
    use, intrinsic :: iso_c_binding, only: c_int
    use global_module, only: MAX_WORD_LENGTH, idp, grid_row, grid_col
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
    use, intrinsic :: iso_c_binding, only: c_int, c_double, c_int8_t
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
    use assets_module
    use key_module, only: key_select, update_key_select
    implicit none(type, external)
    ! Game variables
    integer(c_int) :: found_word_counter
    real(c_float) :: title_timer
    character(len=MAX_WORD_LENGTH) :: user_word

    ! Raylib settings
    integer(kind(screen_state)) :: current_screen
    !! Screen state enum
    integer, parameter :: SCREEN_WIDTH = 800
    integer, parameter :: SCREEN_HEIGHT = 450
    real(c_float), parameter :: MARGIN_FRAC = 0.05
    real(c_float), parameter :: GAP_FRAC = 0.015
    real(c_double), parameter :: MESSAGE_DURATION = 1
    integer(c_int) :: win_w, win_h, i, j, k, n_selected, frames_counter
    integer(c_int) :: margin_x, margin_y, gap_x, gap_y
    integer(c_int) :: x, y, tile_w, tile_h, last_tile
    real(c_float) :: grid_w, grid_h
    character(len=max_input_length) :: dict_err_msg
    ! Logo    ! Settings screen
    type(input_box_type) :: file_input, tile_input, grid_row_input, grid_col_input
    type(button_type) :: submit_settings_button
    ! Message toasts
    type(message_type) :: too_short_message, not_word_message, found_word_message, &
                          duplicate_word_message, dict_error_message, &
                          tile_input_err_message, grid_input_err_message, &
                          too_long_message

    character(len=128) :: tile_input_err_msg_str, grid_row_input_err_msg_str, grid_col_input_err_msg_str
    ! Numeric keys IDs
    logical :: posint_num_key, num_key
    integer :: tile_input_ios, grid_row_ios, grid_col_ios
    ! Keyboard gameplay for the tiles
    type(key_select) :: key_sel_obj
    integer(c_int) :: key_sel_row, key_sel_col
    logical :: key_updated
    ! Initialise raylib window and settings
    call set_config_flags(FLAG_MSAA_4X_HINT)
    call set_config_flags(FLAG_WINDOW_RESIZABLE)
    call init_window(SCREEN_WIDTH, SCREEN_HEIGHT, f_c_str('fBoggle'))
    call set_target_fps(60)

    ! Initalise variables
    key_sel_obj%row_key = -1
    key_sel_obj%elapsed_time = 0.0
    key_sel_row = 0
    key_sel_col = 0
    !fboggle_logo = load_image(f_c_str("/fboggle2.svg"))
    ! Was initialised in assets_module.f90, must be unloaded as it has been loaded into texture
    call load_assets()
    found_word_counter = 0
    dict_err_msg = ""
    n_selected = 0
    grid_row = DEFAULT_GRID_ROWS
    grid_col = DEFAULT_GRID_COLS
    last_tile = 0
    max_tile_size = DEFAULT_MAX_LETTER_PER_TILE
    ! Load into settings screen
    ! Allocate arrays for the game
    allocate (all_tiles(grid_row*grid_col))
    do i = 1, size(all_tiles)
        allocate (character(len=max_tile_size) :: all_tiles(i)%letters)
    end do
    allocate (selected(grid_row*grid_col))
    selected = 0
    current_screen = title_screen
    title_timer = 0.0
    ! Pre-generate grid by default in the background on the first pass
    call new_grid_reset_state(dict_err_msg_obj=dict_err_msg)

    ! Load settings objects in the background
    call create_input_box(0.2, 0.2, 0.2, 0.05, real(measure_text(f_c_str("DICTIONARY PATH"), 40), c_float), 50.0, &
                          MAROON, LIGHTGRAY, 40, "DICTIONARY PATH", file_input)
    ! call create_input_box(real(get_screen_width()/5), real(get_screen_height()/5), &
    !                       amax1(600.0, real(get_screen_width()/5)), 50.0_c_float, 0.1,&
    !                       MAROON, LIGHTGRAY, 40, "Dictionary", file_input)

    ! Letter per tile input

    call create_input_box(0.2, 0.4, 0.2, 0.05, real(measure_text(f_c_str("TILES PER LETTER"), 40), c_float), 50.0, &
                          MAROON, LIGHTGRAY, 40, "TILES PER LETTER", tile_input)

    ! Grid size inputs
    call create_input_box(0.2, 0.6, 0.2, 0.05, real(measure_text(f_c_str("ROWS"), 40), c_float), 50.0, &
                          MAROON, LIGHTGRAY, 40, "ROWS", grid_row_input)
    call create_input_box(0.5, 0.6, 0.2, 0.05, real(measure_text(f_c_str("ROWS"), 40), c_float), 50.0, &
                          MAROON, LIGHTGRAY, 40, "COLUMNS", grid_col_input)
    ! Submit settings button
    call create_button(real(get_screen_width()/2), real(get_screen_height()*0.8), &
                       MAROON, LIGHTGRAY, BLUE, LIGHTGRAY, MAROON, BLACK, "Update Settings", 50, submit_settings_button)

        !! Game Window loop begins
    do while (.not. window_should_close())
        ! select case for screen state, use outside of drawing and inside drawing, per screen
        win_w = get_screen_width()
        win_h = get_screen_height()

        select case (current_screen)
        case (title_screen)
            title_timer = title_timer + get_frame_time()
            if (title_timer > 1.0 - get_frame_time()) then
                current_screen = settings_screen
                title_timer = 0.0
            end if
        case (settings_screen)
            call set_exit_key(KEY_NULL)
            posint_num_key = (is_key_pressed(KEY_ONE) .or. &
                              is_key_pressed(KEY_TWO) .or. &
                              is_key_pressed(KEY_THREE) .or. &
                              is_key_pressed(KEY_FOUR) .or. &
                              is_key_pressed(KEY_FIVE) .or. &
                              is_key_pressed(KEY_SIX) .or. &
                              is_key_pressed(KEY_SEVEN) .or. &
                              is_key_pressed(KEY_EIGHT) .or. &
                              is_key_pressed(KEY_NINE))

            num_key = (posint_num_key .or. is_key_pressed(KEY_ZERO))

            if (is_key_pressed(KEY_ESCAPE)) current_screen = gameplay_screen
            call init_button_interaction(submit_settings_button)
            call init_input_interaction(file_input)
            call init_input_interaction(grid_row_input, num_key)
            call init_input_interaction(grid_col_input, num_key)
            call init_input_interaction(tile_input, posint_num_key)
            ! Update settings -> new dictionary and grid
            if (submit_settings_button%selected) then
                ! TODO: can I simplifiy this?
                ! if it is not numeric, max_tile_size left in previous state
                if (max_tile_size > MAX_WORD_LENGTH) &
              call create_message(too_long_message, "Tile size cannot be longer than every word", MESSAGE_DURATION, RED)
                if (verify(tile_input%string(1:len_trim(tile_input%string)), "0123456789") == 0 &
                    .and. len_trim(tile_input%string) > 0) then
                    read (tile_input%string, *) max_tile_size
                    ! Avoids max_tile_size being set to 0
                    max_tile_size = max(int(1, idp), max_tile_size)
                else
                    write (tile_input_err_msg_str, '(A, I0)') "Error setting tile input, it is left as ", max_tile_size
                    call create_message(tile_input_err_message, tile_input_err_msg_str, MESSAGE_DURATION, RED)
                end if
                ! If grid row is error
                if (verify(grid_row_input%string(1:len_trim(grid_row_input%string)), "0123456789") == 0 &
                    .and. len_trim(grid_row_input%string) > 0) then
                    read (grid_row_input%string, *) grid_row
                    ! minimum is 4x4 grid for Boggle
                    grid_row = max(4, grid_row)

                else
                  write (grid_row_input_err_msg_str, '(A, I0)') "Error setting grid row input, it is left as ", grid_row
                    call create_message(grid_input_err_message, grid_row_input_err_msg_str, MESSAGE_DURATION, RED)
                end if

                ! If grid col is error
                if (verify(grid_col_input%string(1:len_trim(grid_col_input%string)), "0123456789") == 0 &
                    .and. len_trim(grid_col_input%string) > 0) then
                    read (grid_col_input%string, *) grid_col
                    ! minimum is 4x4 grid for Boggle
                    grid_col = max(4, grid_col)
                else
                  write (grid_col_input_err_msg_str, '(A, I0)') "Error setting grid col input, it is left as ", grid_col
                    call create_message(grid_input_err_message, grid_col_input_err_msg_str, MESSAGE_DURATION, RED)
                end if
                call new_grid_reset_state(file_input%string, dict_err_msg)
            end if
        case (gameplay_screen)
            call update_key_select(key_sel_obj, key_sel_row, key_sel_col, key_updated)
            !print *, key_sel_col, key_sel_row
            if (key_sel_col > 0 .and. key_sel_row > 0) then
                k = (key_sel_row - 1)*grid_col + key_sel_col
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
            end if
            call set_exit_key(KEY_ESCAPE)
            if (is_key_pressed(KEY_S)) current_screen = settings_screen
            ! Margins and gaps scale with each dimension separately
            margin_x = nint(MARGIN_FRAC*win_w*0.8, c_int)
            margin_y = nint(MARGIN_FRAC*win_h*0.8, c_int)
            gap_x = nint(GAP_FRAC*win_w*0.8, c_int)
            gap_y = nint(GAP_FRAC*win_h*0.8, c_int)

            ! Whatever space remains is divided evenly among the tiles
            grid_w = real(win_w*0.8 - 2*margin_x - (grid_row - 1)*gap_x)
            grid_h = real(win_h*0.8 - 2*margin_y - (grid_col - 1)*gap_y)
            tile_w = max(1, int(grid_w/grid_col, c_int))
            tile_h = max(1, int(grid_h/grid_row, c_int))

            do i = 1, grid_row
                do j = 1, grid_col
                    k = (i - 1)*grid_col + j
                    x = margin_x + (i - 1)*(tile_w + gap_x)
                    y = margin_y + (j - 1)*(tile_h + gap_y)
                    all_tiles(k)%x = x
                    all_tiles(k)%y = y
                    all_tiles(k)%width = tile_w
                    all_tiles(k)%height = tile_h
                end do
            end do
            ! Tile behaviour
            do k = 1, grid_row*grid_col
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
            ! Required so string is not filled with junk
            user_word = ' '
            if (is_key_pressed(KEY_ENTER) .and. n_selected > 0) then
                call form_word_from_tiles(selected, user_word)
                if (len_trim(user_word) < MIN_WORD_LENGTH) then
                    call create_message(too_short_message, "Word is too short!", MESSAGE_DURATION, RED)
                else
                    is_user_word_in_grid = confirm_found(user_word, found_words)
                    already_found = .false.
                    if (found_word_counter > 0) &
                        already_found = any(found_words_game(1:found_word_counter) == user_word)

                    if (.not. is_user_word_in_grid) then
                        call create_message(not_word_message, "This is not a word!", MESSAGE_DURATION, RED)
                    else if (already_found) then
                      call create_message(duplicate_word_message, "You already found this word!", MESSAGE_DURATION, RED)
                    else
                        found_word_counter = found_word_counter + 1
                        call create_message(found_word_message, "Nice! You found a word!", MESSAGE_DURATION, GREEN)
                        found_words_game(found_word_counter) = user_word
                    end if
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
        case (title_screen)
            call draw_texture(logo_texture, &
                              get_screen_width()/2 - logo_texture%width/2, &
                              get_screen_height()/2 - logo_texture%height/2, WHITE)
        case (settings_screen)
            call draw_update_input(file_input)
            call draw_update_input(tile_input)
            call draw_update_input(grid_row_input)
            call draw_update_input(grid_col_input)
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
            call draw_message(tile_input_err_message)
            call draw_message(grid_input_err_message)
        case (gameplay_screen)
            do k = 1, grid_row*grid_col
                call draw_tile(all_tiles(k), LIGHTGRAY, BLACK)
            end do

            call draw_message(too_short_message)
            call draw_message(not_word_message)
            call draw_message(found_word_message)
            call draw_message(duplicate_word_message)
        end select
        call end_drawing()

    end do
    call unload_assets()
    call close_window()

contains
    subroutine new_grid_reset_state(filepath, dict_err_msg_obj)
        use global_module, only: idp, dimen, tile_array, found_words_game, found_words, &
                                 is_user_word_in_grid, already_found, grid_row, grid_col
        use char_module, only: to_upper
        use randgrid_module, only: generate_letter_grid
        use nghbr_module, only: neighbour_lists, nghbr_map
        use tile_module, only: all_tiles
        implicit none(type, external)

        character(len=*), intent(in), optional :: filepath
        character(len=*), intent(inout) :: dict_err_msg_obj
        ! Initialise new tile
        if (allocated(all_tiles)) deallocate (all_tiles)
        allocate (all_tiles(grid_row*grid_col))
        do i = 1, size(all_tiles)
            allocate (character(len=max_tile_size) :: all_tiles(i)%letters)

        end do

        call generate_letter_grid(int(dimen, idp), tile_array)

        do i = 1, grid_row
            do j = 1, grid_col
                k = (i - 1)*grid_col + j
                all_tiles(k)%letters = to_upper(trim(tile_array(i, j)))
            end do
        end do
        call neighbour_lists(all_tiles, grid_row, grid_col)
        if (present(filepath)) then
            call load_dictionary_and_words(filepath, tile_array, dict_err_msg_obj)
        else

            call load_dictionary_and_words(tile_of_letters=tile_array, err_msg=dict_err_msg_obj)
        end if
        if (allocated(found_words_game)) deallocate (found_words_game)
        allocate (found_words_game(1:size(found_words)))
        found_words_game = ""
        is_user_word_in_grid = .false.
        already_found = .false.

    end subroutine new_grid_reset_state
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
        allocate (found_words(size(filtered_dictionary)))
        if (allocated(letter_grid)) deallocate (letter_grid)
        allocate (character(len=max_tile_size) :: letter_grid(grid_row, grid_col))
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
