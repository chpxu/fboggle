module message_module
    use raylib
    use raylib_util
    use, intrinsic :: iso_c_binding, only: c_double
    implicit none

    private
    public :: message_type, MESSAGE_DURATION
    public :: create_message, draw_message

    type :: message_type
        character(len=128) :: message
        real(c_double) :: expiry
        type(color_type) :: colour
    end type

    real(c_double), parameter :: MESSAGE_DURATION = 1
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

end module message_module
