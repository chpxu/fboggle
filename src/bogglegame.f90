program BoggleGame
   use :: raylib
   use :: raylib_util

   use, intrinsic :: iso_c_binding, only: c_int, c_double
   use global_module
   use char_module, only: to_upper
   use randgrid_module, only: generate_letter_grid
   use nghbr_module
   use tile_module
   implicit none(type, external)

   ! Game settings
   integer(c_int), parameter :: dimen = 2
   integer(c_int), parameter :: sizes(2) = [4, 4]
   character(len=max_tile_size), allocatable :: tile_array(:, :)
   ! Raylib settings
   integer, parameter :: SCREEN_WIDTH = 800
   integer, parameter :: SCREEN_HEIGHT = 450
   real(c_double), parameter :: MARGIN_FRAC = 0.05
   real(c_double), parameter :: GAP_FRAC = 0.015
   integer(c_int)   :: win_w, win_h, i, j, k, n_selected
   integer(c_int)   :: margin_x, margin_y, gap_x, gap_y
   integer(c_int)   :: x, y, tile_w, tile_h, last_tile
   real             :: grid_w, grid_h
   type(tile_type), allocatable :: all_tiles(:)
   logical :: nghbr_map(product(sizes), product(sizes))
   ! Cannot select more tiles than there are available
   n_selected = 0
   call set_config_flags(FLAG_MSAA_4X_HINT)
   call set_config_flags(FLAG_WINDOW_RESIZABLE)
   call init_window(SCREEN_WIDTH, SCREEN_HEIGHT, f_c_str('fBoggle'))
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
   call neighbour_lists(all_tiles, sizes(1), sizes(2), nghbr_map)
   last_tile = 0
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

      do k = 1, product(sizes)
         call draw_tile(all_tiles(k), LIGHTGRAY, BLACK)
      end do
      call end_drawing()

      do k = 1, product(sizes)
         if (.not. all_tiles(k)%selected) cycle
         ! Case 1: first tile of sequence
         if (all_tiles(k)%order == 0 .and. all(all_tiles%order == 0)) then
            n_selected = 1
            all_tiles(k)%order = n_selected
            last_tile = k
            ! Case 2: A previously selected cell, and if the next cell is nghbr
         else if (all_tiles(k)%order == 0 .and. nghbr_map(last_tile, k)) then
            n_selected = n_selected + 1
            all_tiles(k)%order = n_selected
            last_tile = k
            !print *, k, nghbr_map(n_selected, k)
            ! Last cell undone
         else if (all_tiles(k)%order == last_tile) then
            n_selected = n_selected - 1
            all_tiles(k)%order = 0
            if (n_selected > 0) then
               last_tile = findloc(all_tiles%order, n_selected, dim=1)
            else
               last_tile = 0
            end if
            ! Default: reset all to unselected
         else
            all_tiles%order = 0
            n_selected = 0
            last_tile = 0
         end if
      end do
      if (is_key_down(KEY_ENTER) .and. n_selected > 0) then
         !TODO: Handle submission lateer
         all_tiles%order = 0
         n_selected = 0
      end if

   end do

   call close_window()

end program BoggleGame
