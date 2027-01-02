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
    use key_module, only: key_select, update_key_select, num_key_pressed, any_numkey_pressed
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
    integer(c_int) :: win_w, win_h, i, j, k, n_selected
    integer(c_int) :: margin_x, margin_y, gap_x, gap_y
    integer(c_int) :: x, y, tile_w, tile_h, last_tile
    integer(c_int), parameter :: default_fontsize = 40, hint_fontsize = 20, message_fontsize = 30, small_fontsize = 10
    real(c_float) :: grid_w, grid_h
    character(len=max_input_length) :: dict_err_msg
    integer(c_int) :: cursor

    ! Logo    ! Settings screen
    type(fb_input_box) :: fb_dictionary_input
    type(fb_digits_input_box) :: fb_tile_input, fb_grid_row_input, fb_grid_col_input
    type(fb_button_type) :: submit_settings_button
    type(colour_pair_type) :: submit_settings_colours, submit_settings_hover_colours, submit_settings_sel_colours
    ! Message toasts
    type(message_type) :: too_short_message, not_word_message, found_word_message, &
                          duplicate_word_message, &
                          too_long_message

    character(len=128) :: tile_input_err_msg_str, grid_row_input_err_msg_str, grid_col_input_err_msg_str
    ! Numeric keys IDs
    logical :: posint_num_key, num_key
    !integer :: tile_input_ios, grid_row_ios, grid_col_ios
    ! Keyboard gameplay for the tiles
    type(key_select) :: key_sel_obj
    integer(c_int) :: key_sel_row, key_sel_col
    logical :: key_updated
    ! Initialise raylib window and settings
    call set_config_flags(FLAG_MSAA_4X_HINT)
    call set_config_flags(FLAG_WINDOW_RESIZABLE)
    call init_window(SCREEN_WIDTH, SCREEN_HEIGHT, f_c_str('fBoggle'))
    call set_target_fps(60)

    call set_window_min_size(640_c_int, 480_c_int)
    ! Initalise variables
    key_sel_row = 0
    key_sel_col = 0
    ! Was initialised in assets_module.f90, must be unloaded as it has been loaded into texture
    call load_assets()
    found_word_counter = 0
    dict_err_msg = ""
    n_selected = 0
    grid_row = DEFAULT_GRID_ROWS
    grid_col = DEFAULT_GRID_COLS
    last_tile = 0
    max_tile_size = DEFAULT_MAX_LETTER_PER_TILE
    cursor = MOUSE_CURSOR_DEFAULT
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
    submit_settings_colours%fg = MAROON
    submit_settings_colours%bg = LIGHTGRAY
    submit_settings_hover_colours%fg = BLUE
    submit_settings_hover_colours%bg = LIGHTGRAY
    submit_settings_sel_colours%fg = MAROON
    submit_settings_sel_colours%bg = GOLD
    ! Load settings objects in the background
    call fb_init_input_box(0.2, 0.2, 0.2, 0.05, fb_measure_width_with_text("DICTIONARY PATH", default_fontsize), &
             default_fontsize + 10.0, submit_settings_colours, default_fontsize, "DICTIONARY PATH", fb_dictionary_input)

    ! Letter per tile input
    call fb_init_input_box(0.2, 0.4, 0.2, 0.05, fb_measure_width_with_text("TILES PER LETTER", default_fontsize), &
                  default_fontsize + 10.0, submit_settings_colours, default_fontsize, "TILES PER LETTER", fb_tile_input)
    ! Grid size inputs
    call fb_init_input_box(0.2, 0.6, 0.2, 0.05, fb_measure_width_with_text("ROWS", default_fontsize), &
                          default_fontsize + 10.0, submit_settings_colours, default_fontsize, "ROWS", fb_grid_row_input)
    call fb_init_input_box(0.5, 0.6, 0.2, 0.05, fb_measure_width_with_text("ROWS", default_fontsize), &
                       default_fontsize + 10.0, submit_settings_colours, default_fontsize, "COLUMNS", fb_grid_col_input)

    ! Submit settings button
    call fb_create_button(0.5, 0.8, &
                          submit_settings_colours, submit_settings_hover_colours, submit_settings_sel_colours, &
                          "Update Settings", 50, submit_settings_button)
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
            call num_key_pressed()
            posint_num_key = any(any_numkey_pressed(1:9)) .or. any(any_numkey_pressed(11:19))
            num_key = any(any_numkey_pressed)

            if (is_key_pressed(KEY_ESCAPE)) current_screen = gameplay_screen

            call fb_dictionary_input%layout()

            call fb_tile_input%layout()
            call fb_grid_row_input%layout()
            call fb_grid_col_input%layout()
            ! Update settings -> new dictionary and grid
            call submit_settings_button%layout()

            if (submit_settings_button%selected) then
                ! TODO: can I simplifiy this?
                ! if it is not numeric, max_tile_size left in previous state
                if (max_tile_size > MAX_WORD_LENGTH) &
              call create_message(too_long_message, "Tile size cannot be longer than every word", MESSAGE_DURATION, RED)
                if (verify(fb_tile_input%text(1:len_trim(fb_tile_input%text)), "0123456789") == 0 &
                    .and. len_trim(fb_tile_input%text) > 0) then
                    read (fb_tile_input%text, *) max_tile_size
                    ! Avoids max_tile_size being set to 0
                    max_tile_size = max(int(1, idp), max_tile_size)
                end if
                ! If grid row is error
                if (verify(fb_grid_row_input%text(1:len_trim(fb_grid_row_input%text)), "0123456789") == 0 &
                    .and. len_trim(fb_grid_row_input%text) > 0) then
                    read (fb_grid_row_input%text, *) grid_row
                    ! minimum is 4x4 grid for Boggle
                    grid_row = max(4, grid_row)

                end if

                ! If grid col is error
                if (verify(fb_grid_col_input%text(1:len_trim(fb_grid_col_input%text)), "0123456789") == 0 &
                    .and. len_trim(fb_grid_col_input%text) > 0) then
                    read (fb_grid_col_input%text, *) grid_col
                    ! minimum is 4x4 grid for Boggle
                    grid_col = max(4, grid_col)
                end if
                call new_grid_reset_state(fb_dictionary_input%text, dict_err_msg)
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
            grid_w = real(win_w*0.8 - 2*margin_x - (grid_row - 1)*gap_x)
            grid_h = real(win_h*0.8 - 2*margin_y - (grid_col - 1)*gap_y)
            tile_w = max(1, int(grid_w/grid_row, c_int))
            tile_h = max(1, int(grid_h/grid_col, c_int))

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
                call tile_selection(k, nghbr_map, selected, n_selected, last_tile)
            end do
            call update_key_select(key_sel_obj, key_sel_row, key_sel_col, key_updated)
            if (key_updated) then
                k = (key_sel_row - 1)*grid_col + key_sel_col
                if (k >= 1 .and. k <= grid_row*grid_col) then
                    all_tiles(k)%selected = .true.
                    call tile_selection(k, nghbr_map, selected, n_selected, last_tile)
                end if

            end if

            ! Required so string is not filled with junk
            user_word = ' '

            if (is_key_pressed(KEY_ENTER) .and. n_selected > 0) then
                call word_submission(n_selected, user_word, found_word_counter, selected, &
                                     too_short_message, found_word_message, duplicate_word_message, not_word_message)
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
            call fb_dictionary_input%draw()
            call fb_dictionary_input%update(cursor)

            call fb_tile_input%draw()
            call fb_tile_input%update(cursor)
            call fb_grid_row_input%draw()
            call fb_grid_row_input%update(cursor)
            call fb_grid_col_input%draw()
            call fb_grid_col_input%update(cursor)

            call submit_settings_button%draw()
            call submit_settings_button%update(cursor)
            call draw_text(f_c_str("Press 'Update Settings' to start a new game with your updated settings."), &
                           int(submit_settings_button%rect%x), &
                       int(submit_settings_button%rect%y + submit_settings_button%rect%height + 20), hint_fontsize, RED)

            call draw_text(f_c_str("Press ESC to go to gameplay without saving."), &
                           int(submit_settings_button%rect%x), &
                       int(submit_settings_button%rect%y + submit_settings_button%rect%height + 40), hint_fontsize, RED)

            call draw_text(f_c_str("Press BACKSPACE to delete chars..."), int(fb_dictionary_input%rect%x), &
                           int(fb_dictionary_input%rect%y + fb_dictionary_input%rect%height + 40), hint_fontsize, GRAY)
            call draw_text(f_c_str("Leave blank for default dictionary"), int(fb_dictionary_input%rect%x), &
                           int(fb_dictionary_input%rect%y + fb_dictionary_input%rect%height + 20), hint_fontsize, GRAY)
            call draw_text(f_c_str("Default is 1"), int(fb_tile_input%rect%x), &
                           int(fb_tile_input%rect%y + fb_tile_input%rect%height + 20), hint_fontsize, GRAY)
            call draw_text(f_c_str("Minimum and default is 4"), int(fb_grid_row_input%rect%x), &
                           int(fb_grid_row_input%rect%y + fb_grid_row_input%rect%height + 20), hint_fontsize, GRAY)
            call draw_text(f_c_str("Minimum and default is 4"), int(fb_grid_col_input%rect%x), &
                           int(fb_grid_col_input%rect%y + fb_grid_col_input%rect%height + 20), hint_fontsize, GRAY)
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
        use nghbr_module, only: neighbour_lists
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
    !> -------------------------------------------------------------------
    !> subroutine word_submission
    !> -------------------------------------------------------------------
    !!
    !! ### NAME
    !! word_submission
    !!
    !! ### USAGE
    !! `call word_submission(n_selected, user_word, found_word_counter, selected, too_short_message,
    !!    &found_word_message, duplicate_word_message, not_word_message)`
    !!
    !! ### PURPOSE
    !!  Submits notifications via [[message_module:create_message]] for fail and successful word founds
    !!  Allocates correct `user_found` words to an array
    !!
    !! ### INPUTS
    !! ```fortran
    !! integer(c_int), intent(inout) :: n_selected
    !! character(len=*), intent(inout) :: user_word
    !! integer(c_int), intent(inout) :: found_word_counter
    !! integer(c_int), intent(inout) :: selected(:)
    !! type(message_type), intent(inout) :: too_short_message
    !! type(message_type), intent(inout) :: found_word_message
    !! type(message_type), intent(inout) :: duplicate_word_message
    !! type(message_type), intent(inout) :: not_word_message
    !! ```
    !!
    !! ### USES
    !! ```fortran
    !! use, intrinsic :: iso_c_binding, only: c_int
    !! use raylib, only: RED, GREEN, KEY_ENTER, is_key_pressed
    !! use global_module, only: MIN_WORD_LENGTH, found_words_game, is_user_word_in_grid, already_found
    !! use search_module, only: confirm_found
    !! use message_module, only: message_type, MESSAGE_DURATION, create_message
    !! use tile_module, only: form_word_from_tiles, all_tiles
    !! ```
    !!
    !! ### AUTHOR
    !! chpxu
    !!
    !! ### CREATION DATE
    !! 31/12/2026
    !!
    !! ### MODIFICATION HISTORY
    !! - 31/12/2026 chpxu:
    subroutine word_submission(num_sel, candidate_word, found_word_count, tiles_selected, &
                               too_short_msg, found_word_msg, dup_word_msg, not_word_msg)
        use, intrinsic :: iso_c_binding, only: c_int
        !use :: raylib, only:RED, GREEN, KEY_ENTER, is_key_pressed
        use global_module, only: MIN_WORD_LENGTH, found_words_game, is_user_word_in_grid, already_found
        use search_module, only: confirm_found
        use message_module, only: message_type, MESSAGE_DURATION, create_message
        use tile_module, only: form_word_from_tiles, all_tiles
        implicit none
        integer(c_int), intent(inout) :: num_sel, found_word_count, tiles_selected(:)
        character(len=*), intent(inout) :: candidate_word
        type(message_type), intent(inout) :: too_short_msg, not_word_msg, found_word_msg, &
                                             dup_word_msg

        call form_word_from_tiles(tiles_selected, candidate_word)
        if (len_trim(candidate_word) < MIN_WORD_LENGTH) then
            call create_message(too_short_message, "Word is too short!", MESSAGE_DURATION, RED)
            call reset_tile_state(tiles_selected, num_sel)
            return

        end if
        is_user_word_in_grid = confirm_found(candidate_word, found_words)
        already_found = .false.
        if (found_word_count > 0) &
            already_found = any(found_words_game(1:found_word_count) == candidate_word)

        if (.not. is_user_word_in_grid) then
            call create_message(not_word_message, "This is not a word!", MESSAGE_DURATION, RED)
        else if (already_found) then
            call create_message(duplicate_word_message, "You already found this word!", MESSAGE_DURATION, RED)
        else
            found_word_count = found_word_count + 1
            call create_message(found_word_message, "Nice! You found a word!", MESSAGE_DURATION, GREEN)
            found_words_game(found_word_count) = candidate_word
        end if
        call reset_tile_state(tiles_selected, num_sel)
    end subroutine word_submission
    subroutine reset_tile_state(tiles_selected, num_sel)
        use tile_module, only: all_tiles
        implicit none

        integer(c_int), intent(inout) :: num_sel, tiles_selected(:)
        tiles_selected = 0
        all_tiles%order = 0
        num_sel = 0

    end subroutine reset_tile_state
end program BoggleGame
