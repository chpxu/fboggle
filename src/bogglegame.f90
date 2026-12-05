program BoggleGame
    use :: raylib
    use :: raylib_util

    use, intrinsic :: iso_c_binding, only: c_int, c_double
    use global_module
    use char_module, only: to_upper
    use randgrid_module, only: generate_letter_grid
    use nghbr_module
    use tile_module
    use read_module, only: load_dictionary
    use search_module, only: confirm_found
    implicit none(type, external)
    type :: message_type
        character(len=128) :: message
        real(c_double) :: expiry
        type(color_type) :: colour
    end type
    type(message_type) :: too_short_message, not_word_message, found_word_message, &
                          duplicate_word_message
    ! Game settings
    integer(c_int), parameter :: dimen = 2
    integer(c_int), parameter :: sizes(2) = [4, 4]
    character(len=max_tile_size), allocatable :: tile_array(:, :)
    integer(idp) :: dict_unit, dict_stat
    ! Raylib settings
    integer, parameter :: SCREEN_WIDTH = 800
    integer, parameter :: SCREEN_HEIGHT = 450
    real(c_double), parameter :: MARGIN_FRAC = 0.05
    real(c_double), parameter :: GAP_FRAC = 0.015
    real(c_double), parameter :: MESSAGE_DURATION = 1
    integer(c_int) :: win_w, win_h, i, j, k, n_selected
    integer(c_int) :: margin_x, margin_y, gap_x, gap_y
    integer(c_int) :: x, y, tile_w, tile_h, last_tile, found_word_counter
    real(c_double) :: grid_w, grid_h
    logical :: nghbr_map(product(sizes), product(sizes))
    character(len=MAX_WORD_LENGTH) :: user_word
    character(len=MAX_WORD_LENGTH), allocatable :: found_words_game(:)
    ! Begin program

    ! Load dictionary
    ! TODO: let user supply this
    call load_dictionary(trim("dictionary/sowpods.txt"), dict_unit, dict_stat)
    ! dictionary array from global_module is now occupied
    n_selected = 0
    call set_config_flags(FLAG_MSAA_4X_HINT)
    call set_config_flags(FLAG_WINDOW_RESIZABLE)
    call init_window(SCREEN_WIDTH, SCREEN_HEIGHT, f_c_str('fBoggle'))
    call set_target_fps(60)

    !allocate (tile_array(sizes(1), sizes(2)))
    allocate (all_tiles(product(sizes)))
    allocate (selected(product(sizes)))
    allocate (found_words_game(size(dictionary)))
    selected = 0
    found_word_counter = 0
    call generate_letter_grid(int(dimen, idp), int(sizes, idp), int(max_tile_size, idp), tile_array)
    do i = 1, sizes(1)
        do j = 1, sizes(2)
            k = (i - 1)*sizes(2) + j
            all_tiles(k)%letters = to_upper(trim(tile_array(i, j)))
        end do
    end do
    call neighbour_lists(all_tiles, sizes(1), sizes(2), nghbr_map)
    last_tile = 0
    ! Launch game
    do while (.not. window_should_close())

        win_w = get_screen_width()
        win_h = get_screen_height()

        ! Margins and gaps scale with each dimension separately
        margin_x = nint(MARGIN_FRAC*win_w, c_int)
        margin_y = nint(MARGIN_FRAC*win_h, c_int)
        gap_x = nint(GAP_FRAC*win_w, c_int)
        gap_y = nint(GAP_FRAC*win_h, c_int)

        ! Whatever space remains is divided evenly among the tiles
        grid_w = real(win_w - 2*margin_x - (sizes(1) - 1)*gap_x)
        grid_h = real(win_h - 2*margin_y - (sizes(2) - 1)*gap_y)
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

        call begin_drawing()
        call clear_background(RAYWHITE)

        do k = 1, product(sizes)
            call draw_tile(all_tiles(k), LIGHTGRAY, BLACK)
        end do

        call draw_message(too_short_message)
        call draw_message(not_word_message)
        call draw_message(found_word_message)
        call draw_message(duplicate_word_message)
        call end_drawing()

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

        if (is_key_pressed(KEY_ENTER) .and. n_selected < MIN_WORD_LENGTH) &
            call create_message(too_short_message, "Words must be at least 3 letters long", MESSAGE_DURATION, RED)

        if (is_key_down(KEY_ENTER) .and. n_selected >= MIN_WORD_LENGTH) then
            print *, selected
            call form_word_from_tiles(selected, user_word)
            if (confirm_found(user_word) .and. .not. all(user_word .eq. found_words_game)) then
                found_word_counter = found_word_counter + 1
                call create_message(found_word_message, "Nice! You found a word!", MESSAGE_DURATION, GREEN)
                found_words_game(found_word_counter) = user_word
            else if (confirm_found(user_word) .and. all(user_word /= found_words_game)) then
                call create_message(duplicate_word_message, "You already found this word!", MESSAGE_DURATION, RED)
            else
                call create_message(not_word_message, "This is not a word!", MESSAGE_DURATION, RED)
            end if
            print *, user_word

            selected = 0
            all_tiles%order = 0
            n_selected = 0
        end if

    end do

    call close_window()

contains
    subroutine create_message(message, text, duration, colour)
        character(len=*), intent(in) :: text
        real(c_double), intent(in) :: duration
        type(message_type), intent(inout) :: message

        type(color_type), intent(in) :: colour
        message%message = text
        message%expiry = get_time() + duration
        message%colour = colour
    end subroutine create_message
    subroutine draw_message(message)
        implicit none
        type(message_type), intent(in) :: message

        if (get_time() < message%expiry) then
            call draw_text(f_c_str(trim(message%message)), 20, 20, 30, message%colour)
        end if
    end subroutine draw_message
end program BoggleGame
