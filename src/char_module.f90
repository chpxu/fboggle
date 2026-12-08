! -----------------------------------------------------------------------------
! $Id$
! -----------------------------------------------------------------------------
! char_module
! -----------------------------------------------------------------------------
!!  NAME
!!   char_module
!!  PURPOSE
!!   All procedures for character manipulation/processing
!!  USES
!!   global_module :: idp
!!  AUTHOR
!!   chpxu
!!  CREATION DATE
!!  27/11/2026
!!  MODIFICATION HISTORY
!!   02/12/2026 chpxu: proper declaration of variables
!!  08/12/2026 chpxu: add clean_chars function
module char_module
    use global_module, only: idp
    implicit none
    private
    public :: lower_bound, to_lower, to_upper, clean_chars
contains
    ! -------------------------------------------------------------------
    ! function lower_bound
    ! -------------------------------------------------------------------
  !!  NAME
  !!    lower_bound
  !!  USAGE
  !!    lower_bound(string)
  !!  PURPOSE
  !!    Checks whether common substring relative to a dictionary word
  !!  INPUTS
  !!    character(len=*), intent(in) :: string
  !!         String to compare (thread private copy)
  !!  USES
  !!    iso_fortran_env, idp => int64
  !!    global, only: dictionary
  !!  AUTHOR
  !!   chpxu
  !!  CREATION DATE
  !!   22/11/2026
  !!  MODIFICATION HISTORY
  !!   23/11/2026 chpxu: iso_fortran_env int64
  !!   02/12/2026 chpxu: move to char_module
    pure recursive integer(idp) function lower_bound(string, word_count, dictionary)
        implicit none
        character(len=*), intent(in) :: string
        character(len=*), intent(in) :: dictionary(:)
        integer(idp), intent(in) :: word_count
        ! Local variables
        integer(idp) :: low, mid, high

        low = 1
        high = word_count + 1
        do while (low < high)
            mid = (low + high)/2
            if (dictionary(mid) < string) then
                low = mid + 1
            else
                high = mid
            end if

        end do
        lower_bound = low
    end function lower_bound

    ! -------------------------------------------------------------------
    ! function to_lower
    ! -------------------------------------------------------------------
  !!  NAME
  !!   to_lower - lowercase a string
  !!  USAGE
  !!    to_lower(text)
  !!  PURPOSE
  !!    Turns all characters of a string lowercase
  !!  INPUTS
  !!  character(len=*), intent(in) :: text
  !!    String to lowercase
  !!  USES
  !!  AUTHOR
  !!   chpxu
  !!  CREATION DATE
  !!   21/11/2026
  !!  MODIFICATION HISTORY
  !!   02/12/2026 chpxu: move to char_module
    elemental pure function to_lower(text) result(lowered)
        implicit none

        character(len=*), intent(in) :: text
        ! Local variables
        character(len=len(text)) :: lowered
        integer(idp) :: char_position

        lowered = text
        do char_position = 1, len(text)
            if (lowered(char_position:char_position) >= 'A' .and. &
                lowered(char_position:char_position) <= 'Z') then
                lowered(char_position:char_position) = &
                    achar(iachar(lowered(char_position:char_position)) + 32)
            end if
        end do
    end function to_lower
    pure function to_upper(str) result(upper)
        character(len=*), intent(in) :: str
        character(len=len(str)) :: upper
        integer :: i, code

        do i = 1, len(str)
            code = iachar(str(i:i))
            if (code >= iachar('a') .and. code <= iachar('z')) then
                upper(i:i) = achar(code - 32)
            else
                upper(i:i) = str(i:i)
            end if
        end do
    end function to_upper
end module char_module
