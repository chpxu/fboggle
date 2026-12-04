! -----------------------------------------------------------------------------
! $Id$
! -----------------------------------------------------------------------------
! nghbr_module
! -----------------------------------------------------------------------------
!!  NAME
!!   nghbr_module
!!  PURPOSE
!!    Holds variables and subroutines to do with tile indices and neighbours 
!!    This module is only used in bogglegame.f90
!!  USES
!!   intrinsic :: iso_c_binding
!!  AUTHOR
!!   chpxu
!!  CREATION DATE
!!   04/12/2026
!!  MODIFICATION HISTORY
module nghbr_module

   use, intrinsic :: iso_c_binding, only: c_int, c_double
   implicit none
   private
   public :: max_tile_size
   public :: tile_type
   public :: neighbour_lists
   integer(c_int), parameter :: max_tile_size = 1

   ! Keeps track of selected tiles and the order
   !integer(c_int), allocatable :: selected(:)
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
contains
   subroutine neighbour_lists(tiles, rows, columns, nghbr_map)
      implicit none
      type(tile_type), intent(in) :: tiles(:)
      integer(c_int), intent(in) :: rows, columns
      logical, intent(out) :: nghbr_map(size(tiles), size(tiles))
      ! Local variables
      integer(c_int) :: dr, dc, id_dr, id_dc, idx
      integer(c_int) :: i, j

      ! Initialise default
      nghbr_map = .false.
      do i = 1, rows

         do j = 1, columns
            idx = (i - 1)*columns + j
            ! Neighbours can hypothetically be any of the 8
            do dr = -1, 1
            do dc = -1, 1
               if (dr == 0 .and. dc == 0) cycle ! Skip cell itself
               id_dr = i + dr
               id_dc = j + dc
               ! Skip out of bounds
               if (id_dr < 1 .or. id_dr > rows) cycle
               if (id_dc < 1 .or. id_dc > columns) cycle
               nghbr_map(idx, (id_dr - 1)*columns + id_dc) = .true.
            end do
            end do
         end do
      end do

   end subroutine neighbour_lists
end module nghbr_module


