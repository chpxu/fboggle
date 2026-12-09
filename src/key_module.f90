! -----------------------------------------------------------------------------
! key_module
! -----------------------------------------------------------------------------
!!  NAME
!!   key_module
!!  PURPOSE
!!    Holds variables and subroutines to process interaction to do with key presses
!!    This module is only used in bogglegame.f90
!!  USES
!!    tile_module :: all_tiles
!!    nghbr_module :: selected
!!   intrinsic :: iso_c_binding
!!  AUTHOR
!!   chpxu
!!  CREATION DATE
!!   04/12/2026
!!  MODIFICATION HISTORY
module key_module
    ! Intrinsics
    use, intrinsic :: iso_c_binding, only: c_int, c_float, c_double
    ! External imports
    use raylib
    use raylib_util
    ! Project imports
    use tile_module, only: all_tiles
    use nghbr_module, only: selected
    use global_module, only: tile_array

    implicit none(type, external)
    private :: dbl_keypress_timeout
    public :: key_select, update_key_select

    ! TODO: this becomes a setting
    ! Keytimeoutnin seconds
    real(c_float), parameter :: dbl_keypress_timeout = 55
    type :: key_select
        integer(c_int) :: row_key
        real(c_double) :: elapsed_time
    end type key_select
contains
    subroutine is_double_keypress(key_press, is_down)
        implicit none(type, external)
        integer(c_int), intent(out) :: key_press
        logical, intent(out) :: is_down

        ! Local variables
        integer(c_int) :: i
        do i = KEY_ONE, KEY_NINE
            if (is_key_pressed(i)) then
                key_press = i - KEY_ONE + 1

                is_down = .true.
                return
            end if
        end do
        do i = KEY_KP_1, KEY_KP_9
            if (is_key_pressed(i)) then
                key_press = i - KEY_KP_1 + 1
                is_down = .true.
                return
            end if
        end do
        is_down = .false.
    end subroutine is_double_keypress

    subroutine update_key_select(key_obj, target_row, target_col, updated)

        use global_module, only: grid_row, grid_col
        use raylib
        implicit none(type, external)

        type(key_select), intent(inout) :: key_obj
        integer(c_int), intent(out) :: target_row, target_col
        logical, intent(out) :: updated

        !Local variables
        real(c_double) :: current_time
        integer(c_int) :: key_pressed, idx
        logical :: is_down
        updated = .false.
        target_col = -1
        target_row = -1
        current_time = get_time()
        if (key_obj%row_key >= 0 .and. current_time - key_obj%elapsed_time > dbl_keypress_timeout) &
            key_obj%row_key = -1

        call is_double_keypress(key_pressed, is_down)
        if (.not. is_down) return
        idx = key_pressed - 1

        if (key_obj%row_key < 0) then
            if (idx < grid_row) then
                key_obj%row_key = idx
                key_obj%elapsed_time = current_time
            end if
        else
            if (idx < grid_col) then
                target_row = key_obj%row_key
                target_col = idx
                key_obj%row_key = -1
                updated = .true.
            end if
            key_obj%row_key = -1
        end if

    end subroutine update_key_select
end module key_module
