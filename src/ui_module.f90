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
module ui_module
    use raylib
    use raylib_util
    use, intrinsic :: iso_c_binding, only: c_int, c_float
    implicit none
    private
    public :: max_input_length, input_box_type, counter_type
    public :: init_input_interaction, create_input_box, draw_update_input
    public :: button_type, init_button_interaction, create_button, draw_update_button

    public :: fb_measure_width_with_text
    public :: colour_pair_type
    public :: fb_button_type, fb_create_button, fb_input_box, fb_digits_input_box, fb_init_input_box
    public :: def_cursor, text_cursor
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
        !> [[fb_button_dimensions(proc)]]: [TODO:description]
        procedure :: layout => fb_button_dimensions
        !> [[fb_button_click(proc)]]: [TODO:description]
        procedure :: handle_input => fb_button_click
        !> [[fb_button_draw(proc)]]: [TODO:description]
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
    function fb_measure_width_with_text(text, fontsize) result(s)
        implicit none
        character(len=*), intent(in) :: text
        integer(c_int), intent(in) :: fontsize
        real(c_float) :: s
        s = real(measure_text(f_c_str(trim(text)), fontsize), c_float)
    end function fb_measure_width_with_text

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

    subroutine fb_draw_text(text, x, y, fontsize, colour)
        implicit none
        character(len=*), intent(in) :: text
        real(c_float), intent(in) :: x, y
        integer(c_int), intent(in) :: fontsize
        type(color_type), intent(in) :: colour

        call draw_text(f_c_str(text), nint(x), nint(y), fontsize, colour)
    end subroutine fb_draw_text

    subroutine fb_draw_rect_with_text(rect, text, fontsize, colours)
        implicit none
        type(rectangle_type), intent(in) :: rect
        character(len=*), intent(in) :: text
        integer(c_int), intent(in) :: fontsize
        type(colour_pair_type), intent(in) :: colours

        call draw_rectangle_rec(rect, colours%bg)
        call fb_draw_text(text, rect%x + 5.0, rect%y + 8.0, fontsize, colours%fg)
    end subroutine fb_draw_rect_with_text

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

    subroutine fb_calc_rect_scaling_dims(self)
        implicit none
        class(fb_input_box), intent(inout) :: self

        self%rect%x = nint(get_screen_width()*self%scale_x)
        self%rect%y = nint(get_screen_height()*self%scale_y)
        self%rect%width = max(self%min_width, self%scale_w*get_screen_width())
        self%rect%height = max(self%min_height, self%scale_h*get_screen_height())
    end subroutine fb_calc_rect_scaling_dims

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

    subroutine fb_draw_text_on_keypress(self)
        implicit none
        class(fb_input_box), intent(in) :: self

        real(c_float) :: text_cursor_x

        call fb_draw_text(self%prompt, self%rect%x - 5.0, self%rect%y - self%fontsize - 10.0, &
                          self%fontsize + 5, self%base_colours%fg)
        call fb_draw_rect_with_text(self%rect, self%text, self%fontsize, self%base_colours)
        if (self%hovered) then
            text_cursor_x = int(self%rect%x + 8.0 + measure_text(f_c_str(trim(self%text)), self%fontsize), c_int)
            !// Draw blinking underscore char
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

    subroutine fb_init_numeric_input_box(scale_x, scale_y, scale_w, scale_h, min_w, min_h, &
                                         colours, fontsize, numeric_input_box_object)
        implicit none
        integer(c_int), intent(in) :: fontsize
        real(c_float), intent(in) :: scale_x, scale_y, scale_w, scale_h, min_w, min_h
        type(colour_pair_type), intent(in) :: colours
        type(fb_digits_input_box), intent(inout) :: numeric_input_box_object
        numeric_input_box_object%min_height = min_h
        numeric_input_box_object%min_width = min_w
        numeric_input_box_object%base_colours%fg = colours%fg
        numeric_input_box_object%base_colours%bg = colours%bg
        numeric_input_box_object%fontsize = fontsize
        numeric_input_box_object%scale_x = scale_x
        numeric_input_box_object%scale_y = scale_y
        numeric_input_box_object%scale_w = scale_w
        numeric_input_box_object%scale_h = scale_h
    end subroutine fb_init_numeric_input_box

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

    subroutine fb_button_dimensions(self)
        implicit none
        class(fb_button_type), intent(inout) :: self
        self%rect%x = real(get_screen_width(), c_float)*self%scale_x
        self%rect%y = real(get_screen_height(), c_float)*self%scale_y
        call fb_calc_rect_dims(self%rect, self%text, self%fontsize)
    end subroutine fb_button_dimensions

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

    subroutine fb_button_click(self)
        implicit none
        class(fb_button_type), intent(inout) :: self
        !procedure(button_action) :: action
        self%selected = .false.
        if (self%hovered) self%selected = is_mouse_button_pressed(MOUSE_BUTTON_LEFT)
        !if (self%selected) call action
    end subroutine fb_button_click

    !################# old code ########################
    ! do not delete until UI refactor works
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

    function counter_text(self) result(text)
        class(fb_counter_type), intent(in) :: self
        character(len=:), allocatable :: text
        character(len=20) :: number

        write (number, '(i0)') self%count
        text = self%label//": "//trim(number)
    end function counter_text
    subroutine fb_counter_layout(self)
        class(fb_counter_type), intent(inout) :: self
        call fb_calc_rect_dims(self%rect, counter_text(self), self%fontsize)
    end subroutine fb_counter_layout
    subroutine fb_draw_counter(self)
        implicit none
        class(fb_counter_type), intent(in) :: self
        call fb_draw_rect_with_text(self%rect, counter_text(self), &
                                    self%fontsize, self%base_colours)
    end subroutine fb_draw_counter

end module ui_module
