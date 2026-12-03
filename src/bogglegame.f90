program BoggleGame
   use :: raylib
   use :: raylib_util

   use, intrinsic :: iso_c_binding, only: c_int, c_double
   use global_module
   use char_module, only: to_upper
   use randgrid_module, only: generate_letter_grid

   implicit none(type, external)

   ! Game settings
   integer(c_int), parameter :: dimen = 2
   integer(c_int), parameter :: sizes(2) = [4, 4]
   integer(c_int), parameter :: max_tile_size = 2
   character(len=max_tile_size), allocatable :: tile_array(:, :)
   ! Raylib settings
   type(camera3d_type) :: camera
   integer, parameter :: SCREEN_WIDTH = 800
   integer, parameter :: SCREEN_HEIGHT = 450
   real(c_double), parameter :: MARGIN_FRAC = 0.05
   real(c_double), parameter :: GAP_FRAC = 0.015
   integer(c_int)   :: win_w, win_h, i, j
   integer(c_int)   :: margin_x, margin_y, gap_x, gap_y
   integer(c_int)   :: x, y, tile_w, tile_h
   real             :: grid_w, grid_h

   ! Local variables

   call set_config_flags(FLAG_MSAA_4X_HINT)
   call set_config_flags(FLAG_WINDOW_RESIZABLE)
   call init_window(SCREEN_WIDTH, SCREEN_HEIGHT, f_c_str('Fortran + raylib'))
   call set_target_fps(60)

   allocate (tile_array(sizes(1), sizes(2)))
   call generate_letter_grid(int(dimen, idp), int(sizes, idp), int(max_tile_size, idp), tile_array)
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
      call begin_drawing()
      call clear_background(RAYWHITE)
      ! void DrawText(const char *text, int posX, int posY, int fontSize, Color color);
      call draw_text(f_c_str('Hello, World!'), 190, 200, 20, LIGHTGRAY)
      do i = 1, sizes(1)
      do j = 1, sizes(2)
         x = margin_x + (i - 1)*(tile_w + gap_x)
         y = margin_y + (j - 1)*(tile_h + gap_y)
         call draw_rectangle(x, y, tile_w, tile_h, LIGHTGRAY)
         call draw_tile_text(f_c_str(to_upper(trim(tile_array(i, j)))), x, y, tile_w, tile_h, BLACK)
      end do
      end do
      ! void DrawRectangle(int posX, int posY, int width, int height, Color color);
      call end_drawing()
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
                     x + (width/4), y + (height/4), &
                     font_size, colour)
   end subroutine draw_tile_text
end program BoggleGame
