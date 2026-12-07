module screen_module
    use, intrinsic :: iso_c_binding, only: c_int
    implicit none
    private
    public :: screen_state, title_screen, gameplay_screen, settings_screen

    enum, bind(c)
        enumerator :: screen_state = 0

        enumerator :: title_screen = 99
        enumerator :: gameplay_screen = 100
        enumerator :: settings_screen = 101
    end enum

end module screen_module

