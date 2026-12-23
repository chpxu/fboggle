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
    public :: numeric_keys, npad_numeric_keys, any_numkey_pressed, num_key_pressed

    ! TODO: this becomes a setting
    ! Keytimeoutnin seconds
    real(c_float), parameter :: dbl_keypress_timeout = 1.0
    type :: key_select
        integer(c_int) :: row_key = 0
        real(c_double) :: elapsed_time = 0.0
    end type key_select

    ! NUMERIC KEYS
    integer(kind(KEY_ONE)), parameter :: numeric_keys(10) = [ &
                                         KEY_ONE, KEY_TWO, KEY_THREE, KEY_FOUR, KEY_FIVE, KEY_SIX, KEY_SEVEN, &
                                         KEY_EIGHT, KEY_NINE, KEY_ZERO]
    integer(kind(KEY_KP_1)), parameter :: npad_numeric_keys(10) = [ &
                                          KEY_KP_1, KEY_KP_2, KEY_KP_3, KEY_KP_4, KEY_KP_5, KEY_KP_6, KEY_KP_7, &
                                          KEY_KP_8, KEY_KP_9, KEY_KP_0]
    logical :: any_numkey_pressed(20)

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
        target_col = 0
        target_row = 0
        current_time = get_time()
        if (key_obj%row_key > 0 .and. current_time - key_obj%elapsed_time > dbl_keypress_timeout) &
            key_obj%row_key = 0

        call is_double_keypress(key_pressed, is_down)
        if (.not. is_down) return
        idx = key_pressed

        ! If it isnt positive int then key selection is reset
        if (key_obj%row_key == 0) then
            if (idx <= grid_row) then
                key_obj%row_key = idx
                key_obj%elapsed_time = current_time
            end if
        else
            if (idx <= grid_col) then
                target_row = key_obj%row_key
                target_col = idx
                updated = .true.
            end if
            key_obj%row_key = 0
        end if

    end subroutine update_key_select

    subroutine num_key_pressed()
        implicit none(type, external)

        integer :: i
        ! 1-10
        do i = 1, size(numeric_keys)
            any_numkey_pressed(i) = is_key_pressed(numeric_keys(i))
        end do
        do i = 1, size(npad_numeric_keys)
            any_numkey_pressed(i + 10) = is_key_pressed(npad_numeric_keys(i))
        end do

    end subroutine num_key_pressed
end module key_module
