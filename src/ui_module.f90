module ui_module
    use raylib
    use raylib_util
    use, intrinsic :: iso_c_binding, only: c_int, c_float
    implicit none
    private
    public :: max_input_length, input_box_type
    public :: init_input_interaction, create_input_box, draw_update_input
    integer(c_int), parameter :: max_input_length = 1024

    type :: input_box_type
        type(rectangle_type) :: rect
        character(len=max_input_length) :: string
        integer(c_int) :: strlen, frames_counter
        logical :: mouse_over_input
        type(color_type) :: fg_colour, bg_colour
    end type input_box_type
contains
    subroutine init_input_interaction(input_box)
        implicit none
        type(input_box_type), intent(inout) :: input_box
        integer(c_int) :: key
        assoc_obj:associate (obj => input_box)
        obj_props:associate (mouse_over => obj%mouse_over_input, &
                             str => obj%string, strlen => obj%strlen, frames => obj%frames_counter, &
                             rect => obj%rect)

        print *, "INIT v2"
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
            print *, "?", key
            !print *, get_key_name(key)
            do while (key > 0)
                if ((key >= 32) .and. (key <= 126) .and. &
                    strlen < min(len(str), max_input_length)) then
                    print *, "VALID"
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
    subroutine create_input_box(x, y, w, h, fg, bg, input_box_object)
        implicit none

        real(c_float), intent(in) :: x, y, w, h
        type(color_type), intent(in) :: fg, bg
        type(input_box_type), intent(inout) :: input_box_object
        input_box_object%rect%x = x
        input_box_object%rect%y = y
        input_box_object%rect%width = w
        input_box_object%rect%height = h
        input_box_object%strlen = 0
        input_box_object%frames_counter = 0
        input_box_object%string = ""
        input_box_object%mouse_over_input = .false.
        input_box_object%fg_colour = fg
        input_box_object%bg_colour = bg
    end subroutine create_input_box
    subroutine draw_update_input(input_box_object)
        implicit none
        type(input_box_type), intent(in) :: input_box_object

        ! Local variables

        !logical :: mouse_over_input
        assoc_obj:associate (obj => input_box_object)
        obj_prop:associate (rect => obj%rect, bg => obj%bg_colour, fg => obj%fg_colour, &
                            strlen => obj%strlen, str => obj%string)
        call draw_rectangle_rec(rect, bg)
        call draw_text(f_c_str(trim(str(1:strlen))), &
                       int(rect%x + 5.0, c_int), &
                       int(rect%y + 8.0, c_int), 40, fg)
        !print *, strlen
        !print *, "??", trim(str)
        if (obj%mouse_over_input) then
            if (strlen < max_input_length) then
                !// Draw blinking underscore char
                if (mod((obj%frames_counter/20), 2) == 0) &
                    call draw_text(f_c_str("_"), &
                                   int(rect%x + 8 + measure_text(f_c_str(str(1:strlen)), 40), c_int), &
                                   int(rect%y + 12, c_int), 40, fg); 
            end if
        end if
        end associate obj_prop
        end associate assoc_obj
    end subroutine draw_update_input
end module
