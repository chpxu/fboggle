! -----------------------------------------------------------------------------
! $Id$
! -----------------------------------------------------------------------------
! randgrid_module
! -----------------------------------------------------------------------------
!!  NAME
!!   randgrid_module
!!  PURPOSE
!!   Procedures to generate a random rectilinear grid or cuboid of letters
!!  USES
!!  AUTHOR
!!   chpxu
!!  CREATION DATE
!!   03/12/2026
!!  MODIFICATION HISTORY

module randgrid_module
    use global_module, only: idp, rdp
    implicit none
    private :: random_letter, generate_tiles
    private :: LETTER_WEIGHTS, ALPHABET, ALPHABET_SIZE
    public :: generate_letter_grid

    integer(idp), parameter :: ALPHABET_SIZE = 26
    character(len=ALPHABET_SIZE), parameter :: ALPHABET = 'abcdefghijklmnopqrstuvwxyz'
    integer(idp), parameter :: LETTER_WEIGHTS(ALPHABET_SIZE) = [8, 2, 3, 4, 12, 2, 2, 6, 7, 1, &
                                                                1, 4, 2, 7, 8, 2, 1, 6, 6, 9, 3, 1, 2, 1, 2, 1]

contains
    subroutine generate_letter_grid(dimen, tile_array)
        use global_module, only: max_tile_size, grid_row, grid_col
        implicit none

        integer(idp), intent(in) :: dimen
        !integer(idp), intent(in) :: max_tile_size
        character(len=:), allocatable, intent(out) :: tile_array(:, :)

        ! Local variables

        character(len=:), allocatable :: row_letters(:)
        integer, allocatable :: seeds(:)
        integer :: seed_length
        integer(idp) :: i

        if ((dimen > 3) .or. (rank(tile_array) > 3)) &
            stop "Cannot have more than three dimensions in Boggle!"
        if ((dimen /= rank(tile_array))) &
            stop "Size of array of number of tiles in each dimension, sizes, not equal to number of dimensions, dimens"
        !if (allocated(tile_array)) deallocate(tile_array)
        call random_seed(size=seed_length)
        seeds = 42069 + [(26*i, i=1, seed_length)]
        !call random_seed(put=seeds)
        ! Each tile should be automagically generated

        if (allocated(row_letters)) deallocate (row_letters)
        allocate (character(len=max_tile_size) :: row_letters(grid_col*grid_row))
        call generate_tiles(max_tile_size, row_letters)
        !grid_size = sizes(idx)
        !select rank (tile_array)
        ! rank (1)
        !     allocate (character(len=max_tile_size) :: tile_array(grid_row))
        !     tile_array = reshape(row_letters, shape(tile_array))
        ! rank (2)

        if (allocated(tile_array)) deallocate (tile_array)
        allocate (character(len=max_tile_size) :: tile_array(grid_row, grid_col))

        tile_array = reshape(row_letters, shape(tile_array))
        !rank (3)
        !    allocate (character(len=max_tile_size) :: tile_array(sizes(1), sizes(2), sizes(3)))
        !    tile_array = reshape(row_letters, shape(tile_array))
        !rank default
        !    stop "Cannot allocate letters for beyond-2D Boggle"
        !end select
        deallocate (row_letters)
    end subroutine generate_letter_grid
    impure elemental subroutine generate_tiles(max_tile_size, letter_tile)
        implicit none

        integer(idp), intent(in) :: max_tile_size
        character(len=max_tile_size), intent(out) :: letter_tile

        ! Local variables
        integer(idp) :: idx, tile_len, n_letters
        real(rdp) :: random_real
        character(len=max_tile_size) :: tile
        tile = ""
        call random_number(random_real)
        n_letters = int(random_real*max_tile_size) + 1
        n_letters = min(n_letters, max_tile_size)
        do idx = 1, n_letters
            tile(idx:idx) = random_letter()
        end do
        letter_tile = trim(tile)
    end subroutine generate_tiles
    function random_letter() result(letter)

        implicit none

        character :: letter
        real(rdp) :: random_real
        integer(idp) :: target_weight, cumsum, letter_idx

        call random_number(random_real)
        target_weight = int(random_real*sum(LETTER_WEIGHTS))
        cumsum = 0
        do letter_idx = 1, ALPHABET_SIZE
            cumsum = cumsum + LETTER_WEIGHTS(letter_idx)
            if (target_weight < cumsum) then
                letter = ALPHABET(letter_idx:letter_idx)
                return
            end if
        end do ! letter_idx
    end function random_letter
end module randgrid_module
