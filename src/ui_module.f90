!| -----------------------------------------------------------------------------
!> ui_module
!> -----------------------------------------------------------------------------
!!  NAME
!!   ui_module
!!  PURPOSE
!!   variables and procedures for the generation of ui elements in bogglegame
!!  USES
!!   intrinsic :: iso_c_binding
!!  AUTHOR
!!   chpxu
!!  CREATION DATE
!!   06/12/2026
!!  MODIFICATION HISTORY
!|
module ui_module
    use raylib
    use raylib_util
    use, intrinsic :: iso_c_binding, only: c_int, c_float
    implicit none
    private
    public :: max_input_length, input_box_type, counter_type
    public :: init_input_interaction, create_input_box, draw_update_input
    public :: button_type, init_button_interaction, create_button, draw_update_button
    integer(c_int), parameter :: max_input_length = 1024

    !> An input box is a rect with hover state and character input
    type :: input_box_type
        type(rectangle_type) :: rect
        character(len=max_input_length) :: string, prestr
        integer(c_int) :: strlen, frames_counter, fontsize
        logical :: mouse_over_input
        type(color_type) :: fg_colour, bg_colour
        real(c_float) :: scale_x, scale_y, scale_w, scale_h, min_width, min_height  ! (0,1) for fractional scaling
    end type input_box_type

    ! A button is just a rectangle with fixed text and hover state that does something
    type :: button_type
        type(rectangle_type) :: rect
        character(len=max_input_length) :: text
        integer(c_int) :: strlen, frames_counter, fontsize
        logical :: mouse_over, selected
        type(color_type) :: fg_colour, bg_colour, fg_hover_colour, bg_hover_colour, fg_sel_colour, bg_sel_colour
    end type button_type

    !> UI element to keep track of a single counter variable (e.g. points)
    type :: counter_type
        !> rectangle which holds the _entire_ object
        type(rectangle_type) :: rect
        !> Name/label of the counter. Will be displayed in the game UI
        character(len=max_input_length) :: label = "COUNTER"
        !> Variable holding the value. Will be updated, so must be `intent(inout)` for all subroutines
        integer(c_int) :: count = 0
        !> Style variables
        integer(c_int) :: fontsize = 40
        type(color_type) :: fg_colour, bg_colour
    end type counter_type
contains
    subroutine init_input_interaction(input_box, key_filter)
        implicit none
        type(input_box_type), intent(inout) :: input_box
        logical, intent(in), optional :: key_filter
        logical :: default_key_filter
        integer(c_int) :: key
        assoc_obj:associate (obj => input_box)
        obj_props:associate (mouse_over => obj%mouse_over_input, &
                             str => obj%string, strlen => obj%strlen, frames => obj%frames_counter, &
                             rect => obj%rect)

        mouse_over = .false.
        ! State: if mouse is over the box
        if (check_collision_point_rec(get_mouse_position(), rect)) mouse_over = .true.
        if (mouse_over) then
            frames = frames + 1
        else
            frames = 0
        end if

        if (mouse_over) then
            call set_mouse_cursor(MOUSE_CURSOR_IBEAM)
            key = get_char_pressed()
            do while (key > 0)
                ! Either the key filter is just normal characters or it can be restricted
                ! The caller is relegated to checking obj%string if it contains the right characters

                default_key_filter = ((key >= 32) .and. (key <= 126))
                if (present(key_filter)) default_key_filter = (default_key_filter .and. key_filter)
                if (default_key_filter .and. strlen < min(len(str), max_input_length)) then

                    strlen = strlen + 1
                    str(strlen:strlen) = achar(key)
                end if
                key = get_char_pressed()
            end do

            if (is_key_pressed(KEY_BACKSPACE) .or. is_key_pressed_repeat(KEY_BACKSPACE)) then
                if (strlen > 0) then

                    str(strlen:strlen) = ' '
                    strlen = strlen - 1
                end if
            end if
        else
            call set_mouse_cursor(MOUSE_CURSOR_DEFAULT)
        end if
        end associate obj_props
        end associate assoc_obj
    end subroutine init_input_interaction
    subroutine create_input_box(scale_x, scale_y, scale_w, scale_h, min_w, min_h, fg, bg, fontsize, prestr, input_box_object)
        implicit none
        integer(c_int), intent(in) :: fontsize
        real(c_float), intent(in) :: scale_x, scale_y, scale_w, scale_h, min_w, min_h
        type(color_type), intent(in) :: fg, bg
        character(len=*), intent(in) :: prestr
        type(input_box_type), intent(inout) :: input_box_object
        input_box_object%rect%x = 0
        input_box_object%rect%y = 0
        input_box_object%rect%width = 0
        input_box_object%rect%height = 0
        input_box_object%min_height = min_h
        input_box_object%min_width = min_w
        input_box_object%strlen = 0
        input_box_object%frames_counter = 0
        input_box_object%string = ""
        input_box_object%mouse_over_input = .false.
        input_box_object%fg_colour = fg
        input_box_object%bg_colour = bg
        input_box_object%fontsize = fontsize
        input_box_object%scale_x = scale_x
        input_box_object%scale_y = scale_y
        input_box_object%scale_w = scale_w
        input_box_object%scale_h = scale_h
        input_box_object%prestr = prestr
    end subroutine create_input_box
    subroutine draw_update_input(input_box_object)
        implicit none
        type(input_box_type), intent(inout) :: input_box_object

        ! Local variables

        assoc_obj:associate (obj => input_box_object)
        obj_prop:associate (rect => obj%rect, bg => obj%bg_colour, fg => obj%fg_colour, &
                            strlen => obj%strlen, str => obj%string)
        rect%x = real(get_screen_width())*obj%scale_x
        rect%y = real(get_screen_height())*obj%scale_y

        rect%width = amax1(obj%min_width, obj%scale_w*get_screen_width())
        rect%height = amax1(obj%min_height, obj%scale_h*get_screen_height())
        call draw_text(f_c_str(trim(obj%prestr)), &
                       int(rect%x - 5.0, c_int), &
                       int(rect%y - obj%fontsize - 10.0, c_int), obj%fontsize + 5, fg)
        call draw_rectangle_rec(rect, bg)
        call draw_text(f_c_str(trim(str(1:strlen))), &
                       int(rect%x + 5.0, c_int), &
                       int(rect%y + 8.0, c_int), obj%fontsize, fg)
        if (obj%mouse_over_input) then
            if (strlen < max_input_length) then
                !// Draw blinking underscore char
                if (mod((obj%frames_counter/20), 2) == 0) &
                    call draw_text(f_c_str("_"), &
                                   int(rect%x + 8 + measure_text(f_c_str(str(1:strlen)), obj%fontsize), c_int), &
                                   int(rect%y + 12, c_int), obj%fontsize, fg); 
            end if
        end if
        end associate obj_prop
        end associate assoc_obj
    end subroutine draw_update_input

    subroutine create_button(x, y, fg, bg, hover_fg, hover_bg, sel_fg, sel_bg, text, fontsize, button_object)
        implicit none
        integer(c_int), intent(in) :: fontsize
        real(c_float), intent(in) :: x, y
        type(color_type), intent(in) :: fg, bg, hover_fg, hover_bg, sel_fg, sel_bg

        character(len=*), intent(in) :: text
        type(button_type), intent(inout) :: button_object

        button_object%rect%x = x
        button_object%rect%y = y
        button_object%strlen = len(text)
        button_object%text = text
        button_object%mouse_over = .false.
        button_object%fg_colour = fg
        button_object%bg_colour = bg
        button_object%fg_hover_colour = hover_fg
        button_object%bg_hover_colour = hover_bg
        button_object%fg_sel_colour = sel_fg
        button_object%bg_sel_colour = sel_bg
        button_object%fontsize = fontsize
        button_object%selected = .false.
    end subroutine create_button

    subroutine init_button_interaction(button)
        implicit none
        type(button_type), intent(inout) :: button
        assoc_obj:associate (obj => button)
        obj_props:associate (mouse_over => obj%mouse_over, &
                             str => obj%text, strlen => obj%strlen, &
                             rect => obj%rect)

        mouse_over = .false.
        ! State: if mouse is over the box
        if (check_collision_point_rec(get_mouse_position(), rect)) mouse_over = .true.

        if (mouse_over) then
            call set_mouse_cursor(MOUSE_CURSOR_POINTING_HAND)
        else
            call set_mouse_cursor(MOUSE_CURSOR_DEFAULT)
        end if
        end associate obj_props
        end associate assoc_obj
    end subroutine init_button_interaction

    subroutine draw_update_button(x, y, button_object)
        implicit none
        type(button_type), intent(inout) :: button_object
        real(c_float), intent(in) :: x, y
        ! Local variables

        assoc_obj:associate (obj => button_object)
        obj_prop:associate (rect => obj%rect, bg => obj%bg_colour, fg => obj%fg_colour, &
                            strlen => obj%strlen, str => obj%text)
        rect%x = x
        rect%y = y
        rect%width = amax1(50.0, real(measure_text(f_c_str(str), int(obj%fontsize, c_int))))
        rect%height = amax1(50.0_c_float, real(obj%fontsize + 10.0))
        call draw_rectangle_rec(rect, bg)
        ! If hover and clicked
        if (obj%mouse_over .and. is_mouse_button_pressed(MOUSE_BUTTON_LEFT)) then
            call draw_rectangle_rec(rect, obj%bg_sel_colour)
            call draw_text(f_c_str(trim(str(1:strlen))), &
                           int(rect%x + 5.0, c_int), &
                           int(rect%y + 8.0, c_int), obj%fontsize, obj%fg_sel_colour)
            obj%selected = .true.
            ! Just hover
        else if (obj%mouse_over) then
            call draw_rectangle_rec(rect, obj%bg_hover_colour)
            call draw_text(f_c_str(trim(str(1:strlen))), &
                           int(rect%x + 5.0, c_int), &
                           int(rect%y + 8.0, c_int), obj%fontsize, obj%fg_hover_colour)

            obj%selected = .false.
        else
            ! Nothing

            obj%selected = .false.
            call draw_rectangle_rec(rect, obj%bg_colour)
            call draw_text(f_c_str(trim(str(1:strlen))), &
                           int(rect%x + 5.0, c_int), &
                           int(rect%y + 8.0, c_int), obj%fontsize, obj%fg_colour)

        end if
        end associate obj_prop
        end associate assoc_obj
    end subroutine draw_update_button
    subroutine create_counter(x, y, fg, bg, text, fontsize, counter_obj)
        implicit none
        integer(c_int), intent(in) :: fontsize
        real(c_float), intent(in) :: x, y
        type(color_type), intent(in) :: fg, bg

        character(len=*), intent(in) :: text
        type(counter_type), intent(inout) :: counter_obj

        counter_obj%rect%x = x
        counter_obj%rect%y = y
        counter_obj%label = text
        counter_obj%fg_colour = fg
        counter_obj%bg_colour = bg
        counter_obj%fontsize = fontsize
    end subroutine create_counter

    subroutine draw_counter(x, y, counter_object)
        implicit none
        type(counter_type), intent(inout) :: counter_object
        real(c_float), intent(in) :: x, y
        ! Local variables

        assoc_obj:associate (obj => counter_object)
        obj_prop:associate (rect => obj%rect, bg => obj%bg_colour, fg => obj%fg_colour, str => obj%label)
        rect%x = x
        rect%y = y
        rect%width = amax1(50.0, real(measure_text(f_c_str(str), int(obj%fontsize, c_int))))
        rect%height = amax1(50.0_c_float, real(obj%fontsize + 10.0))
        call draw_rectangle_rec(rect, bg)
        call draw_text(f_c_str(trim(str)), &
                       int(rect%x + 5.0, c_int), &
                       int(rect%y + 8.0, c_int), obj%fontsize, fg)

        end associate obj_prop
        end associate assoc_obj
    end subroutine draw_counter

end module ui_module
