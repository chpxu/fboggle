module state_module

   use, intrinsic :: iso_c_binding, only: c_int, c_double
   implicit none
   private
   public :: max_tile_size
   public :: tile_type
   integer(c_int), parameter :: max_tile_size = 1
   ! Each tile keeps track of its own state, since
   ! pointers to rectangles doesn't really exist
   type :: tile_type
      character(len=max_tile_size) :: letters
      integer(c_int) :: x = 0, y = 0
      integer(c_int) :: height = 0, width = 0
      logical :: hovered = .false.
      logical :: selected = .false.
      integer(c_int) :: order = 0
   end type tile_type
end module state_module

program BoggleGame
   use :: raylib
   use :: raylib_util

   use, intrinsic :: iso_c_binding, only: c_int, c_double
   use global_module
   use char_module, only: to_upper
   use randgrid_module, only: generate_letter_grid
   use state_module
   implicit none(type, external)

   ! Game settings
   integer(c_int), parameter :: dimen = 2
   integer(c_int), parameter :: sizes(2) = [4, 4]
   character(len=max_tile_size), allocatable :: tile_array(:, :)
   ! Raylib settings
   type(camera3d_type) :: camera
   integer, parameter :: SCREEN_WIDTH = 800
   integer, parameter :: SCREEN_HEIGHT = 450
   real(c_double), parameter :: MARGIN_FRAC = 0.05
   real(c_double), parameter :: GAP_FRAC = 0.015
   integer(c_int)   :: win_w, win_h, i, j, k, n_selected
   integer(c_int)   :: margin_x, margin_y, gap_x, gap_y
   integer(c_int)   :: x, y, tile_w, tile_h
   real             :: grid_w, grid_h
   type(tile_type), allocatable :: all_tiles(:)

   ! Local variables

   call set_config_flags(FLAG_MSAA_4X_HINT)
   call set_config_flags(FLAG_WINDOW_RESIZABLE)
   call init_window(SCREEN_WIDTH, SCREEN_HEIGHT, f_c_str('Fortran + raylib'))
   call set_target_fps(60)

   allocate (tile_array(sizes(1), sizes(2)))
   allocate (all_tiles(product(sizes)))
   call generate_letter_grid(int(dimen, idp), int(sizes, idp), int(max_tile_size, idp), tile_array)
   do i = 1, sizes(1)
      do j = 1, sizes(2)
         k = (i - 1)*sizes(2) + j
         all_tiles(k)%letters = to_upper(trim(tile_array(i, j)))
      end do
   end do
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

      ! void DrawText(const char *text, int posX, int posY, int fontSize, Color color);
      !call draw_text(f_c_str('Hello, World!'), 190, 200, 20, LIGHTGRAY)
      do k = 1, product(sizes)
         call draw_tile(all_tiles(k), LIGHTGRAY, BLACK)
      end do
      ! void DrawRectangle(int posX, int posY, int width, int height, Color color);
      call end_drawing()

      do k = 1, product(sizes)
         if (.not. all_tiles(k)%selected) cycle
         if (all_tiles(k)%order == 0) then
            n_selected = n_selected + 1
            all_tiles(k)%order = n_selected
         else if (all_tiles(k)%order == n_selected) then
            n_selected = n_selected - 1
            all_tiles(k)%order = 0
         end if
      end do
      ! 257 = enter
      if (is_key_down(KEY_ENTER) .and. n_selected > 0) then
         !TODO: Handle submission lateer
         all_tiles%order = 0
         n_selected = 0
      end if

   end do

   call close_window()

contains
   subroutine draw_tile_text(text, pos_x, pos_y, width, height, colour)
      implicit none
      character(len=*), intent(in) :: text
      integer(c_int), intent(in) :: pos_x, pos_y, width, height

      type(color_type), intent(in) :: colour
      integer(c_int) :: font_size, text_width

      font_size = max(10, nint(0.8*height, c_int))
      do
         text_width = measure_text(f_c_str(text), font_size)
         if (text_width <= nint(0.8*width, c_int) .or. font_size < 10) exit
         font_size = font_size - 2
      end do
      call draw_text(f_c_str(text), &
                     pos_x + (width/4), pos_y + (height/4), &
                     font_size, colour)
   end subroutine draw_tile_text
   subroutine draw_tile(tile, static_bg_colour, static_fg_colour)
      implicit none
      type(tile_type), intent(inout) :: tile
      type(color_type), intent(in) :: static_bg_colour, static_fg_colour
      type(color_type)  :: bg_colour, fg_colour
      !x = margin_x + (i - 1)*(width + gap_x)
      !y = margin_y + (j - 1)*(height + gap_y)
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
end program BoggleGame
