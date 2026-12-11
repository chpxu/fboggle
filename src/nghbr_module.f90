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
!!    04/12/2026 chpxu: tile_type moved to tile_module.f90
module nghbr_module

    use, intrinsic :: iso_c_binding, only: c_int, c_double
    implicit none
    private
    public :: neighbour_lists, selected
    ! A giant adjacency matrix
    logical, allocatable, public :: nghbr_map(:, :)
    ! Keeps track of selected tiles and the order
    integer(c_int), allocatable :: selected(:)
contains
    subroutine neighbour_lists(tiles, rows, columns)
        use tile_module, only: tile_type

        implicit none
        type(tile_type), intent(in) :: tiles(:)
        integer(c_int), intent(in) :: rows, columns

        ! Local variables
        integer(c_int) :: dr, dc, id_dr, id_dc, idx
        integer(c_int) :: i, j

        ! Initialise nghbr_map adjacency matrix
        if (allocated(nghbr_map)) deallocate (nghbr_map)
        allocate (nghbr_map(size(tiles), size(tiles)))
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

