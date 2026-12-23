! -----------------------------------------------------------------------------
! $Id$
! -----------------------------------------------------------------------------
! tile_module
! -----------------------------------------------------------------------------
!!  NAME
!!   tile_module
!!  PURPOSE
!!    Holds variables and subroutines to do with tile drawing, creation and data
!!      processing
!!    This module is only used in bogglegame.f90
!!  USES
!!   intrinsic :: iso_c_binding
!!  AUTHOR
!!   chpxu
!!  CREATION DATE
!!   04/12/2026
!!  MODIFICATION HISTORY

module tile_module

    use, intrinsic :: iso_c_binding, only: c_int
    use raylib
    use raylib_util
    use global_module, only: max_tile_size, MAX_WORD_LENGTH

    implicit none

    private :: draw_tile_text
    public :: tile_type
    public :: draw_tile, cursor_over_tile
    public :: all_tiles
    type :: tile_type
        character(len=:), allocatable :: letters
        integer(c_int) :: x = 0, y = 0
        integer(c_int) :: height = 0, width = 0
        logical :: hovered = .false.
        logical :: selected = .false.
        integer(c_int) :: order = 0
    end type tile_type

    type(tile_type), allocatable :: all_tiles(:)
contains
    subroutine draw_tile_text(text, pos_x, pos_y, width, height, colour)
        use assets_module, only: c059_bold
        implicit none
        character(len=*), intent(in) :: text
        ! tile positions meant to contain the text
        integer(c_int), intent(in) :: pos_x, pos_y, width, height

        type(color_type), intent(in) :: colour
        integer(c_int) :: font_size
        type(vector2_type) :: font_position, text_size
        real(c_float), parameter :: font_spacing = 2.0
        integer(c_int), parameter :: min_font_size = 10, font_step = 1

        font_size = int(floor(0.8*height), c_int)
        font_size = max(min_font_size, font_size - mod(font_size, font_step))
        do
            text_size = measure_text_ex(c059_bold, f_c_str(text), &
                                        real(font_size, c_float), font_spacing)
            if (text_size%x <= 1.0*width .or. font_size <= min_font_size) exit
            font_size = int(floor(1.0*height), c_int)
            font_size = max(min_font_size, font_size - mod(font_size, font_step))
            !font_size = font_size - 2
        end do
        font_position%x = real(nint(real(pos_x, c_float) + 0.5*(width - text_size%x)), c_float)
        font_position%y = real(nint(real(pos_y, c_float) + 0.5*(height - text_size%y)), c_float)

        call draw_text_ex(c059_bold, f_c_str(text), &
                          font_position, real(font_size, c_float), font_spacing, colour)
    end subroutine draw_tile_text
    subroutine draw_tile(tile, static_bg_colour, static_fg_colour)
        implicit none
        type(tile_type), intent(inout) :: tile
        type(color_type), intent(in) :: static_bg_colour, static_fg_colour
        type(color_type) :: bg_colour, fg_colour
        call cursor_over_tile(tile)
        if (tile%order > 0) then
            bg_colour = GOLD
            fg_colour = BLACK
        else if (tile%hovered) then
            bg_colour = static_fg_colour
            fg_colour = static_bg_colour
        else
            bg_colour = static_bg_colour
            fg_colour = static_fg_colour
        end if

        call draw_rectangle(tile%x, tile%y, tile%width, tile%height, bg_colour)
        call draw_tile_text(f_c_str(tile%letters), tile%x, tile%y, tile%width, tile%height, fg_colour)
    end subroutine draw_tile

    subroutine cursor_over_tile(tile)
        implicit none
        type(tile_type), intent(inout) :: tile
        logical :: inside

        integer(c_int) :: mouse_x, mouse_y
        inside = .false.
        mouse_x = get_mouse_x()
        mouse_y = get_mouse_y()
        tile%hovered = tile%x <= mouse_x .and. mouse_x < tile%x + tile%width &
                       .and. tile%y <= mouse_y .and. mouse_y < tile%y + tile%height
        tile%selected = tile%hovered .and. is_mouse_button_pressed(MOUSE_BUTTON_LEFT)
    end subroutine cursor_over_tile
    subroutine form_word_from_tiles(tile_indices, word)
        use, intrinsic :: iso_c_binding, only: c_int
        use char_module, only: to_lower
        implicit none
        integer(c_int), intent(in) :: tile_indices(:)
        character(len=MAX_WORD_LENGTH), intent(out) :: word
        integer :: i, n, piece_len
        character(len=max_tile_size) :: piece
        character(len=100) :: tmp_word
        tmp_word = ""
        piece = ""
        n = 0
        do i = 1, size(tile_indices)
            if (tile_indices(i) < 1 .or. tile_indices(i) > size(all_tiles)) cycle
            piece = trim(all_tiles(tile_indices(i))%letters)
            piece_len = len_trim(piece)
            if (piece_len == 0) cycle
            if (n + piece_len > MAX_WORD_LENGTH) stop "Total length of word too long"
            word(n + 1:n + piece_len) = piece
            n = n + piece_len
        end do
        word = trim(adjustl(to_lower(word)))

    end subroutine form_word_from_tiles
    subroutine tile_selection(k, nghbr_map, selected, n_selected, last_tile)
        implicit none(type, external)
        integer, intent(in) :: k
        integer(c_int), intent(inout) :: n_selected, last_tile, selected(:)
        logical, intent(in) :: nghbr_map(:, :)
        ! Case 1: first tile of sequence
        if (all_tiles(k)%order == 0 .and. all(all_tiles%order == 0)) then
            n_selected = 1
            all_tiles(k)%order = n_selected
            last_tile = k
            selected(1) = k
            ! Case 2: A previously selected cell, and if the next cell is nghbr
        else if (all_tiles(k)%order == 0 .and. nghbr_map(last_tile, k) .and. last_tile > 0) then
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

    end subroutine tile_selection
end module tile_module
