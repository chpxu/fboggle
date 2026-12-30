!| -----------------------------------------------------------------------------
!> ui_module
!> -----------------------------------------------------------------------------
!!  NAME
!!   ui_module
!!  PURPOSE
!!   variables and procedures for the generation of ui elements (buttons, user input etc) in bogglegame
!!  All custom UI elements are prefixed with `fb_` to avoid clashes with fortran-raylib and raylib-gui
!!    For code relating to the tiles, see `tile_module.f90`
!!  USES
!!   intrinsic :: iso_c_binding
!!  AUTHOR
!!   chpxu
!!  CREATION DATE
!!   06/12/2026
!!  MODIFICATION HISTORY
!|    22/12/2026 chpxu: OOP refactor
!!  30/12/2026 chpxu: Remove old code and document
module ui_module
    use raylib
    use raylib_util
    use, intrinsic :: iso_c_binding, only: c_int, c_float
    implicit none
    private
    public :: fb_measure_width_with_text
    public :: colour_pair_type
    public :: fb_button_type, fb_create_button, fb_input_box, fb_digits_input_box, fb_init_input_box, fb_create_counter
    public :: def_cursor, text_cursor, max_input_length
    integer(c_int), parameter :: max_input_length = 1024

    integer(c_int), parameter :: def_cursor = MOUSE_CURSOR_DEFAULT
    integer(c_int), parameter :: text_cursor = MOUSE_CURSOR_IBEAM
    type :: colour_pair_type
        type(color_type) :: fg, bg
    end type colour_pair_type
    !> Declares the abstract type that describes every UI element
    type, abstract :: fb_base_ui_element
        !> The rectangle for the element
        type(rectangle_type) :: rect
        !> fg_colour: text colour
        !> bg_colour: colour of the rectangle
        type(colour_pair_type) :: base_colours
        !> Font size
        integer(c_int) :: fontsize
        !> Number of frames hovered
        integer(c_int) :: hover_frames
        !> Cursor to track
        integer(c_int) :: cursor = MOUSE_CURSOR_DEFAULT
        !> Hovered/selected state
        logical :: hovered = .false.
        logical :: selected = .false.
        real(c_float) :: scale_x, scale_y, scale_w, scale_h, min_width, min_height

    contains
        !> `update` procedure, every UI element must be able to update its own state
        !> non_overridable: each extension of a UI element updates the same way, either through
        !> mouse interaction (e.g. buttons, or accessible text input), keyboard input etc
        procedure, non_overridable :: update
        !> Every UI element must `draw` itself
        procedure(draw_ui), deferred :: draw
        !> Every UI element must handle user input
        procedure :: handle_input => no_action
        !> Every UI element must calculate its properties (e.g. what to draw etc)
        !> This should be called before `update()`
        procedure :: layout => no_action
    end type fb_base_ui_element

    !> Declares the signature of every draw call for a ui element
    abstract interface
        subroutine draw_ui(self)
            import :: fb_base_ui_element
            class(fb_base_ui_element), intent(in) :: self
        end subroutine draw_ui
    end interface
    !abstract interface
    !    subroutine button_action(self)
    !        import :: fb_button_type
    !        class(fb_button_type), intent(in) :: self
    !    end subroutine button_action
    !end interface

    !> type fb_input_box: Declares a generic character input box
    !| ```fortran
    !    !Usage: first, declare the element:
    !   type(fb_input_box) :: my_input_box
    !   ! Then initialise it  - this example is from bogglegame.f90
    !   call fb_init_input_box(0.2, 0.2, 0.2, 0.05, fb_measure_width_with_text("DICTIONARY PATH", default_fontsize), &
    !       default_fontsize + 10.0, colours, default_fontsize, "DICTIONARY PATH", my_input_box)
    ! Before the begin loop, call the subroutines which let it update itself
    ! call my_input_box%layout()
    ! ! Inside drawing loop:
    ! call fb_dictionary_input%draw()
    ! call my_input_box%update(cursor)

    !| ```

    type, extends(fb_base_ui_element) :: fb_input_box
        !> [TODO:description]
        character(len=:), allocatable :: text, prompt
        !> [TODO:description]
        !> [TODO:description]
        integer :: max_length = max_input_length
    contains
        !> [[accepts_alphanum(proc)]]: [TODO:description]
        procedure :: accepts => accepts_alphanum
        !> [[fb_input_box_dimensions(proc)]]: [TODO:description]
        procedure :: layout => fb_calc_rect_scaling_dims
        !> [[fb_update_text_on_keypress(proc)]]: [TODO:description]
        procedure :: handle_input => fb_update_text_on_keypress
        !> [[fb_draw_text_on_keypress(proc)]]: [TODO:description]
        procedure :: draw => fb_draw_text_on_keypress

    end type fb_input_box

    !> Declares a numeric-only input box
    type, extends(fb_input_box) :: fb_digits_input_box
    contains
        procedure :: accepts => accepts_numeric
        procedure :: value => digit_value
    end type fb_digits_input_box

    !> Declares a button: it is an interactable UI element with hovered/selected state
    !> It has no user text input
    type, extends(fb_base_ui_element) :: fb_button_type
        !> Button text
        character(len=:), allocatable :: text
        !> [[colour_pair_type]]: background and foreground colours for mouse hover
        !> and selected states
        type(colour_pair_type) :: hover_colours, sel_colours
    contains
        !> [[fb_button_dimensions(proc)]]: [Subroutine which sets the button sizes]
        procedure :: layout => fb_button_dimensions
        !> [[fb_button_click(proc)]]: [Subroutine which models clicking]
        procedure :: handle_input => fb_button_click
        !> [[fb_button_draw(proc)]]: [Subroutine which draws to the window]
        procedure :: draw => fb_button_draw
    end type fb_button_type

    !> A counter element is a non-interactable element which just keeps track of a variable
    type, extends(fb_base_ui_element) :: fb_counter_type
        character(len=:), allocatable :: label
        !> Variable holding the value. Will be updated,
        !> so must be `intent(inout)` for all subroutines
        integer(c_int) :: count = 0

    contains
        procedure :: layout => fb_counter_layout
        procedure :: draw => fb_draw_counter
    end type fb_counter_type

contains
    !> -------------------------------------------------------------------
    !> function fb_measure_width_with_text
    !> -------------------------------------------------------------------
    !!
    !! ### NAME
    !! fb_measure_width_with_text
    !!
    !! ### USAGE
    !! `s = fb_measure_width_with_text(text, fontsize)`
    !!
    !! ### PURPOSE
    !! Wrapper function around [[raylib:measure_text]] to handle type conversion.
    !! using [[raylib:f_c_str]] for null-termination, and fontsizes
    !!
    !! ### INPUTS
    !! ```fortran
    !! character(len=*), intent(in) :: text
    !! integer(c_int), intent(in) :: fontsize
    !! ```
    !!
    !! ### RESULT
    !! ```fortran
    !! real(c_float) :: s
    !! ```
    !!
    !! ### USES
    !! None
    !!
    !! ### AUTHOR
    !! chpxu
    !!
    !! ### CREATION DATE
    !! 30/12/2026
    !!
    !! ### MODIFICATION HISTORY
    function fb_measure_width_with_text(text, fontsize) result(s)
        implicit none
        character(len=*), intent(in) :: text
        integer(c_int), intent(in) :: fontsize
        real(c_float) :: s
        s = real(measure_text(f_c_str(trim(text)), fontsize), c_float)
    end function fb_measure_width_with_text

    !> -------------------------------------------------------------------
    !> subroutine update
    !> -------------------------------------------------------------------
    !!
    !! ### NAME
    !! update
    !!
    !! ### USAGE
    !! `call update(self, cursor)`
    !!
    !! ### PURPOSE
    !! Updates the UI element every frame
    !!
    !! ### INPUTS
    !! ```fortran
    !! class(fb_base_ui_element), intent(inout) :: self
    !! integer(c_int), intent(inout) :: cursor
    !! ```
    !!
    !! ### USES
    !! None
    !!
    !! ### AUTHOR
    !! chpxu
    !!
    !! ### CREATION DATE
    !! 30/12/2026
    !!
    !! ### MODIFICATION HISTORY
    subroutine update(self, cursor)
        implicit none
        class(fb_base_ui_element), intent(inout) :: self
        integer(c_int), intent(inout) :: cursor

        call self%layout()
        self%hovered = check_collision_point_rec(get_mouse_position(), self%rect)
        if (self%hovered) then
            self%hover_frames = self%hover_frames + 1
        else
            self%hover_frames = 0
        end if
        call self%handle_input()
        if (self%hovered) cursor = self%cursor
    end subroutine update

    subroutine no_action(self)
        implicit none
        class(fb_base_ui_element), intent(inout) :: self
    end subroutine no_action

    !> -------------------------------------------------------------------
    !> subroutine fb_draw_text
    !> -------------------------------------------------------------------
    !!
    !! ### NAME
    !! fb_draw_text
    !!
    !! ### USAGE
    !! `call fb_draw_text(text, x, y, fontsize, colour)`
    !!
    !! ### PURPOSE
    !! Wrapper subroutine around [[raylib:draw_text]] to handle null-termination,
    !! fontsize, colour and types for x,y
    !!
    !! ### INPUTS
    !! ```fortran
    !! character(len=*), intent(in) :: text
    !! real(c_float), intent(in) :: x
    !! real(c_float), intent(in) :: y
    !! integer(c_int), intent(in) :: fontsize
    !! type(color_type), intent(in) :: colour
    !! ```
    !!
    !! ### USES
    !! None
    !!
    !! ### AUTHOR
    !! chpxu
    !!
    !! ### CREATION DATE
    !! 30/12/2026
    !!
    !! ### MODIFICATION HISTORY
    subroutine fb_draw_text(text, x, y, fontsize, colour)
        implicit none
        character(len=*), intent(in) :: text
        real(c_float), intent(in) :: x, y
        integer(c_int), intent(in) :: fontsize
        type(color_type), intent(in) :: colour

        call draw_text(f_c_str(text), nint(x), nint(y), fontsize, colour)
    end subroutine fb_draw_text

    !> -------------------------------------------------------------------
    !> subroutine fb_draw_rect_with_text
    !> -------------------------------------------------------------------
    !!
    !! ### NAME
    !! fb_draw_rect_with_text
    !!
    !! ### USAGE
    !! `call fb_draw_rect_with_text(rect, text, fontsize, colours)`
    !!
    !! ### PURPOSE
    !! Wrapper subroutine to call directly draw a rectangle with
    !! [[raylib:draw_rectangle_rec(rect, colours%bg)]] and text inside it
    !!
    !! ### INPUTS
    !! ```fortran
    !! type(rectangle_type), intent(in) :: rect
    !! character(len=*), intent(in) :: text
    !! integer(c_int), intent(in) :: fontsize
    !! type(colour_pair_type), intent(in) :: colours
    !! ```
    !!
    !! ### USES
    !! None
    !!
    !! ### AUTHOR
    !! chpxu
    !!
    !! ### CREATION DATE
    !! 30/12/2026
    !!
    !! ### MODIFICATION HISTORY
    subroutine fb_draw_rect_with_text(rect, text, fontsize, colours)
        implicit none
        type(rectangle_type), intent(in) :: rect
        character(len=*), intent(in) :: text
        integer(c_int), intent(in) :: fontsize
        type(colour_pair_type), intent(in) :: colours

        call draw_rectangle_rec(rect, colours%bg)
        call fb_draw_text(text, rect%x + 5.0, rect%y + 8.0, fontsize, colours%fg)
    end subroutine fb_draw_rect_with_text

    !> -------------------------------------------------------------------
    !> subroutine fb_calc_rect_dims
    !> -------------------------------------------------------------------
    !!
    !! ### NAME
    !! fb_calc_rect_dims
    !!
    !! ### USAGE
    !! `call fb_calc_rect_dims(rect, text, fontsize)`
    !!
    !! ### PURPOSE
    !! Subroutine which sets a rectangle's width and height given text
    !! Used for UI elements which must contain its fixed text, e.g. buttons
    !! This is used on the layout() procedure of said UI elements.
    !!
    !! ### INPUTS
    !! ```fortran
    !! type(rectangle_type), intent(inout) :: rect
    !! character(len=*), intent(in) :: text
    !! integer(c_int), intent(in) :: fontsize
    !! ```
    !!
    !! ### USES
    !! None
    !!
    !! ### AUTHOR
    !! chpxu
    !!
    !! ### CREATION DATE
    !! 30/12/2026
    !!
    !! ### MODIFICATION HISTORY
    !! - 30/12/2026 chpxu:
    subroutine fb_calc_rect_dims(rect, text, fontsize)
        implicit none
        type(rectangle_type), intent(inout) :: rect
        character(len=*), intent(in) :: text
        integer(c_int), intent(in) :: fontsize

        integer(c_int) :: text_length

        text_length = measure_text(f_c_str(trim(text)), fontsize)
        ! Initial rectangle dimensions calculated from text and fontsize
        rect%width = max(50, text_length + 10)
        rect%height = max(50, fontsize + 10)

    end subroutine fb_calc_rect_dims

    !> -------------------------------------------------------------------
    !> subroutine fb_init_input_box
    !> -------------------------------------------------------------------
    !!
    !! ### NAME
    !! fb_init_input_box
    !!
    !! ### USAGE
    !! `call fb_init_input_box(scale_x, scale_y, scale_w, scale_h, min_w, min_h, colours, fontsize, prompt, input_box_object)`
    !!
    !! ### PURPOSE
    !! Constructor to create a genericn input box
    !!
    !! ### INPUTS
    !! ```fortran
    !! real(c_float), intent(in) :: scale_x
    !! real(c_float), intent(in) :: scale_y
    !! real(c_float), intent(in) :: scale_w
    !! real(c_float), intent(in) :: scale_h
    !! real(c_float), intent(in) :: min_w
    !! real(c_float), intent(in) :: min_h
    !! type(colour_pair_type), intent(in) :: colours
    !! integer(c_int), intent(in) :: fontsize
    !! character(len=*), intent(in) :: prompt
    !! class(fb_input_box), intent(inout) :: input_box_object
    !! ```
    !!
    !! ### USES
    !! None
    !!
    !! ### AUTHOR
    !! chpxu
    !!
    !! ### CREATION DATE
    !! 30/12/2026
    !!
    !! ### MODIFICATION HISTORY
    subroutine fb_init_input_box(scale_x, scale_y, scale_w, scale_h, min_w, min_h, colours, fontsize, prompt, input_box_object)
        implicit none
        integer(c_int), intent(in) :: fontsize
        real(c_float), intent(in) :: scale_x, scale_y, scale_w, scale_h, min_w, min_h
        type(colour_pair_type), intent(in) :: colours
        class(fb_input_box), intent(inout) :: input_box_object
        character(len=*), intent(in) :: prompt
        input_box_object%prompt = prompt
        input_box_object%text = ""
        input_box_object%min_height = min_h
        input_box_object%min_width = min_w
        input_box_object%base_colours%fg = colours%fg
        input_box_object%base_colours%bg = colours%bg
        input_box_object%fontsize = fontsize
        input_box_object%scale_x = scale_x
        input_box_object%scale_y = scale_y
        input_box_object%scale_w = scale_w
        input_box_object%scale_h = scale_h
    end subroutine fb_init_input_box

    !> -------------------------------------------------------------------
    !> subroutine fb_calc_rect_scaling_dims
    !> -------------------------------------------------------------------
    !!
    !! ### NAME
    !! fb_calc_rect_scaling_dims
    !!
    !! ### USAGE
    !! `call fb_calc_rect_scaling_dims(self)`
    !!
    !! ### PURPOSE
    !! Subroutine which sets a rectangle's width and height as a given fraction of available space
    !! Used for UI elements which will scale dynamically regardless of text
    !!
    !!
    !! ### INPUTS
    !! ```fortran
    !! class(fb_input_box), intent(inout) :: self
    !! ```
    !!
    !! ### USES
    !! None
    !!
    !! ### AUTHOR
    !! chpxu
    !!
    !! ### CREATION DATE
    !! 30/12/2026
    !!
    !! ### MODIFICATION HISTORY
    !! - 30/12/2026 chpxu:
    subroutine fb_calc_rect_scaling_dims(self)
        implicit none
        class(fb_input_box), intent(inout) :: self

        self%rect%x = nint(get_screen_width()*self%scale_x)
        self%rect%y = nint(get_screen_height()*self%scale_y)
        self%rect%width = max(self%min_width, self%scale_w*get_screen_width())
        self%rect%height = max(self%min_height, self%scale_h*get_screen_height())
    end subroutine fb_calc_rect_scaling_dims

    !> -------------------------------------------------------------------
    !> subroutine fb_update_text_on_keypress
    !> -------------------------------------------------------------------
    !!
    !! ### NAME
    !! fb_update_text_on_keypress
    !!
    !! ### USAGE
    !! `call fb_update_text_on_keypress(self)`
    !!
    !! ### PURPOSE
    !! Updates the %text attribute of an input_box when a key or BACKSPACE
    !! is pressed. Accounts for key restrictions, e.g. [[fb_digits_input_box]]%accepts
    !!
    !! ### INPUTS
    !! ```fortran
    !! class(fb_input_box), intent(inout) :: self
    !! ```
    !!
    !! ### USES
    !! None
    !!
    !! ### AUTHOR
    !! chpxu
    !!
    !! ### CREATION DATE
    !! 30/12/2026
    !!
    !! ### MODIFICATION HISTORY
    subroutine fb_update_text_on_keypress(self)
        implicit none
        class(fb_input_box), intent(inout) :: self
        integer(c_int) :: key
        logical :: back_pressed_repeat, back_pressed

        back_pressed = .false.
        back_pressed_repeat = .false.
        if (.not. self%hovered) then
            call set_mouse_cursor(MOUSE_CURSOR_DEFAULT)
            return
        end if
        call set_mouse_cursor(MOUSE_CURSOR_IBEAM)
        key = get_char_pressed()
        do while (key > 0)
            ! Filtering happens here, with the `fb_input_box` having the key filter
            if (self%accepts(key) .and. len(self%text) < self%max_length) &
                self%text = self%text//achar(key)
            key = get_char_pressed()
        end do

        back_pressed = is_key_pressed(KEY_BACKSPACE)

        back_pressed_repeat = is_key_pressed_repeat(KEY_BACKSPACE)
        if (back_pressed .or. back_pressed_repeat) then
            if (len(self%text) > 0) &
                self%text = self%text(:len(self%text) - 1)

        end if
    end subroutine fb_update_text_on_keypress

    !> -------------------------------------------------------------------
    !> subroutine fb_draw_text_on_keypress
    !> -------------------------------------------------------------------
    !!
    !! ### NAME
    !! fb_draw_text_on_keypress
    !!
    !! ### USAGE
    !! `call fb_draw_text_on_keypress(self)`
    !!
    !! ### PURPOSE
    !! Subroutine for drawing on an [[fb_input_box]]: cursor blink and text
    !!
    !! ### INPUTS
    !! ```fortran
    !! class(fb_input_box), intent(in) :: self
    !! ```
    !!
    !! ### USES
    !! None
    !!
    !! ### AUTHOR
    !! chpxu
    !!
    !! ### CREATION DATE
    !! 30/12/2026
    !!
    !! ### MODIFICATION HISTORY
    subroutine fb_draw_text_on_keypress(self)
        implicit none
        class(fb_input_box), intent(in) :: self

        real(c_float) :: text_cursor_x

        call fb_draw_text(self%prompt, self%rect%x - 5.0, self%rect%y - self%fontsize - 10.0, &
                          self%fontsize + 5, self%base_colours%fg)
        call fb_draw_rect_with_text(self%rect, self%text, self%fontsize, self%base_colours)
        if (self%hovered) then
            text_cursor_x = int(self%rect%x + 8.0 + measure_text(f_c_str(trim(self%text)), self%fontsize), c_int)
            ! Draw blinking underscore char
            if (mod((self%hover_frames/20), 2) == 0) &
                call fb_draw_text("_", text_cursor_x, &
                                  self%rect%y + 6.0, self%fontsize, self%base_colours%fg); 
        end if
    end subroutine fb_draw_text_on_keypress

    logical function accepts_alphanum(self, key)
        implicit none
        class(fb_input_box), intent(in) :: self
        integer(c_int), intent(in) :: key
        accepts_alphanum = key >= 32 .and. key <= 126
    end function accepts_alphanum

    logical function accepts_numeric(self, key)
        implicit none
        class(fb_digits_input_box), intent(in) :: self
        integer(c_int), intent(in) :: key
        accepts_numeric = key >= iachar('0') .and. key <= iachar('9')
    end function accepts_numeric
    integer function digit_value(self)
        class(fb_digits_input_box), intent(in) :: self
        integer :: status

        read (self%text, *, iostat=status) digit_value
        if (len(self%text) == 0 .or. status /= 0) digit_value = 0
    end function digit_value

    !> -------------------------------------------------------------------
    !> subroutine fb_create_button
    !> -------------------------------------------------------------------
  !!
  !! ### NAME
  !! fb_create_button
  !!
  !! ### USAGE
  !! `call fb_create_button(scale_x, scale_y, colours, hover_colours, selected_colours, text, fontsize, button_object)`
  !!
  !! ### PURPOSE
  !! Constructor for buttons
  !!
  !! ### INPUTS
  !! ```fortran
  !! real(c_float), intent(in) :: scale_x
  !! real(c_float), intent(in) :: scale_y
  !! type(colour_pair_type), intent(in) :: colours
  !! type(colour_pair_type), intent(in) :: hover_colours
  !! type(colour_pair_type), intent(in) :: selected_colours
  !! character(len=*), intent(in) :: text
  !! integer(c_int), intent(in) :: fontsize
  !! type(fb_button_type), intent(inout) :: button_object
  !! ```
  !!
  !! ### USES
  !! None
  !!
  !! ### AUTHOR
  !! chpxu
  !!
  !! ### CREATION DATE
  !! 30/12/2026
  !!
  !! ### MODIFICATION HISTORY
  !! - 30/12/2026 chpxu:
  subroutine fb_create_button(scale_x, scale_y, colours, hover_colours, selected_colours, text, fontsize, button_object)
        implicit none
        real(c_float), intent(in) :: scale_x, scale_y
        type(colour_pair_type), intent(in) :: colours, hover_colours, selected_colours
        character(len=*), intent(in) :: text
        integer(c_int), intent(in) :: fontsize
        type(fb_button_type), intent(inout) :: button_object

        button_object%scale_x = scale_x
        button_object%scale_y = scale_y
        button_object%base_colours = colours
        button_object%hover_colours = hover_colours
        button_object%sel_colours = selected_colours
        button_object%text = text
        button_object%fontsize = fontsize
        button_object%cursor = MOUSE_CURSOR_POINTING_HAND
        button_object%selected = .false.
    end subroutine fb_create_button

    !> -------------------------------------------------------------------
    !> subroutine fb_button_dimensions
    !> -------------------------------------------------------------------
    !!
    !! ### NAME
    !! fb_button_dimensions
    !!
    !! ### USAGE
    !! `call fb_button_dimensions(self)`
    !!
    !! ### PURPOSE
    !! Subroutine for button dimensions
    !!
    !! ### INPUTS
    !! ```fortran
    !! class(fb_button_type), intent(inout) :: self
    !! ```
    !!
    !! ### USES
    !! None
    !!
    !! ### AUTHOR
    !! chpxu
    !!
    !! ### CREATION DATE
    !! 30/12/2026
    !!
    !! ### MODIFICATION HISTORY
    !! - 30/12/2026 chpxu:
    subroutine fb_button_dimensions(self)
        implicit none
        class(fb_button_type), intent(inout) :: self
        self%rect%x = real(get_screen_width(), c_float)*self%scale_x
        self%rect%y = real(get_screen_height(), c_float)*self%scale_y
        call fb_calc_rect_dims(self%rect, self%text, self%fontsize)
    end subroutine fb_button_dimensions

    !> -------------------------------------------------------------------
    !> subroutine fb_button_draw
    !> -------------------------------------------------------------------
    !!
    !! ### NAME
    !! fb_button_draw
    !!
    !! ### USAGE
    !! `call fb_button_draw(self)`
    !!
    !! ### PURPOSE
    !! Subroutine to be called in the drawing loop of raylibn to draw button
    !!
    !! ### INPUTS
    !! ```fortran
    !! class(fb_button_type), intent(in) :: self
    !! ```
    !!
    !! ### USES
    !! None
    !!
    !! ### AUTHOR
    !! chpxu
    !!
    !! ### CREATION DATE
    !! 30/12/2026
    !!
    !! ### MODIFICATION HISTORY
    !! - 30/12/2026 chpxu:
    subroutine fb_button_draw(self)
        implicit none
        class(fb_button_type), intent(in) :: self
        type(colour_pair_type) :: modified_colours
        modified_colours = self%base_colours
        if (self%hovered) modified_colours = self%hover_colours
        if (self%hovered .and. is_mouse_button_down(MOUSE_BUTTON_LEFT)) then
            modified_colours = self%sel_colours
        end if
        call fb_draw_rect_with_text(self%rect, self%text, self%fontsize, modified_colours)
    end subroutine fb_button_draw

    !> -------------------------------------------------------------------
    !> subroutine fb_button_click
    !> -------------------------------------------------------------------
    !!
    !! ### NAME
    !! fb_button_click
    !!
    !! ### USAGE
    !! `call fb_button_click(self)`
    !!
    !! ### PURPOSE
    !! Updates state of  a button when clicked. May accept a callback in the future.
    !!
    !! ### INPUTS
    !! ```fortran
    !! class(fb_button_type), intent(inout) :: self
    !! ```
    !!
    !! ### USES
    !! None
    !!
    !! ### AUTHOR
    !! chpxu
    !!
    !! ### CREATION DATE
    !! 30/12/2026
    !!
    !! ### MODIFICATION HISTORY
    !! - 30/12/2026 chpxu:
    subroutine fb_button_click(self)
        implicit none
        class(fb_button_type), intent(inout) :: self
        !procedure(button_action) :: action
        self%selected = .false.
        if (self%hovered) self%selected = is_mouse_button_pressed(MOUSE_BUTTON_LEFT)
        !if (self%selected) call action
    end subroutine fb_button_click

    !> -------------------------------------------------------------------
    !> subroutine fb_create_counter
    !> -------------------------------------------------------------------
    !!
    !! ### NAME
    !! fb_create_counter
    !!
    !! ### USAGE
    !! `call fb_create_counter(x, y, colours, text, fontsize, counter_obj)`
    !!
    !! ### PURPOSE
    !! Constructor for a counter element. It is a rectangle with text describing
    !! what is being kept track of (e.g. Points) and the counter value.
    !!
    !! ### INPUTS
    !! ```fortran
    !! real(c_float), intent(in) :: x
    !! real(c_float), intent(in) :: y
    !! type(colour_pair_type), intent(in) :: colours
    !! character(len=*), intent(in) :: text
    !! integer(c_int), intent(in) :: fontsize
    !! type(fb_counter_type), intent(inout) :: counter_obj
    !! ```
    !!
    !! ### USES
    !! None
    !!
    !! ### AUTHOR
    !! chpxu
    !!
    !! ### CREATION DATE
    !! 30/12/2026
    !!
    !! ### MODIFICATION HISTORY
    subroutine fb_create_counter(x, y, colours, text, fontsize, counter_obj)
        implicit none
        integer(c_int), intent(in) :: fontsize
        real(c_float), intent(in) :: x, y
        type(colour_pair_type), intent(in) :: colours

        character(len=*), intent(in) :: text
        type(fb_counter_type), intent(inout) :: counter_obj

        counter_obj%rect%x = x
        counter_obj%rect%y = y
        counter_obj%label = text
        counter_obj%base_colours%fg = colours%fg
        counter_obj%base_colours%bg = colours%bg
        counter_obj%fontsize = fontsize
    end subroutine fb_create_counter

    !> -------------------------------------------------------------------
    !> function counter_text
    !> -------------------------------------------------------------------
    !!
    !! ### NAME
    !! counter_text
    !!
    !! ### USAGE
    !! `text = counter_text(self)`
    !!
    !! ### PURPOSE
    !! Returns the text form of the counter value
    !!
    !! ### INPUTS
    !! ```fortran
    !! class(fb_counter_type), intent(in) :: self
    !! ```
    !!
    !! ### RESULT
    !! ```fortran
    !! character(len=:), allocatable :: text
    !! ```
    !!
    !! ### USES
    !! None
    !!
    !! ### AUTHOR
    !! chpxu
    !!
    !! ### CREATION DATE
    !! 30/12/2026
    !!
    !! ### MODIFICATION HISTORY
    !! - 30/12/2026 chpxu:
    function counter_text(self) result(text)
        class(fb_counter_type), intent(in) :: self
        character(len=:), allocatable :: text
        character(len=20) :: number

        write (number, '(i0)') self%count
        text = self%label//": "//trim(number)
    end function counter_text

    !> -------------------------------------------------------------------
    !> subroutine fb_counter_layout
    !> -------------------------------------------------------------------
    !!
    !! ### NAME
    !! fb_counter_layout
    !!
    !! ### USAGE
    !! `call fb_counter_layout(self)`
    !!
    !! ### PURPOSE
    !! Sets drawing parameters of  the initial counter
    !!
    !! ### INPUTS
    !! ```fortran
    !! class(fb_counter_type), intent(inout) :: self
    !! ```
    !!
    !! ### USES
    !! None
    !!
    !! ### AUTHOR
    !! chpxu
    !!
    !! ### CREATION DATE
    !! 30/12/2026
    !!
    !! ### MODIFICATION HISTORY
    !! - 30/12/2026 chpxu:
    subroutine fb_counter_layout(self)
        class(fb_counter_type), intent(inout) :: self
        call fb_calc_rect_dims(self%rect, counter_text(self), self%fontsize)
    end subroutine fb_counter_layout

    !> -------------------------------------------------------------------
    !> subroutine fb_draw_counter
    !> -------------------------------------------------------------------
    !!
    !! ### NAME
    !! fb_draw_counter
    !!
    !! ### USAGE
    !! `call fb_draw_counter(self)`
    !!
    !! ### PURPOSE
    !! Draws the counter - should be called in the `begin_drawing()` of raylib.
    !!
    !! ### INPUTS
    !! ```fortran
    !! class(fb_counter_type), intent(in) :: self
    !! ```
    !!
    !! ### USES
    !! None
    !!
    !! ### AUTHOR
    !! chpxu
    !!
    !! ### CREATION DATE
    !! 30/12/2026
    !!
    !! ### MODIFICATION HISTORY
    subroutine fb_draw_counter(self)
        implicit none
        class(fb_counter_type), intent(in) :: self
        call fb_draw_rect_with_text(self%rect, counter_text(self), &
                                    self%fontsize, self%base_colours)
    end subroutine fb_draw_counter

end module ui_module
