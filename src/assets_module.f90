! -----------------------------------------------------------------------------
! $Id$
! -----------------------------------------------------------------------------
! assets_module
! -----------------------------------------------------------------------------
!!  NAME
!!   assets_module
!!  PURPOSE
!!   All subroutines for initialising static assets (e.g. fonts, images etc)
!!    When loading in static images, run 
!!      $ xxd -i path/to/static/asset includes/goodfilename.h 
!!    Then create a C file including this header, and compile it with 
!!      $gcc -c goodfilename.c 
!!    to get a .o file. Add the .c file to src/CMakeLists.txt and compile project
!!    Add the binding inside the module declaration and use as appropriate
!!  USES
!!   iso_c_binding :: c_int, c_int8_t, c_null_ptr, c_char
!!  AUTHOR
!!   chpxu
!!  CREATION DATE
!!  07/12/2026
!!  MODIFICATION HISTORY
!!   08/12/2026 chpxu: Add font loading
!
module assets_module
    use raylib
    use raylib_util
    use, intrinsic :: iso_c_binding, only: c_int8_t, c_int, c_char, c_null_ptr
    implicit none(type, external)
    private
    public :: logo_texture, load_assets, unload_assets
    public :: c059_bold

    ! fBoggle Logo
    integer, parameter :: LOGO_SIZE = 51363
    character(kind=c_char), target, bind(C, name="src_fboggle2_png") :: logo_png(LOGO_SIZE)
    integer(c_int), bind(C, name="src_fboggle2_png_len") :: logo_png_len
    type(texture2d_type), save :: logo_texture
    
    ! Default ext font: c059-Bold.ttf in assets/
    integer, parameter :: FONT_ARRAY_SIZE = 215028
    character(kind=c_char), target, bind(C, name="assets_C059_Bold_ttf") :: text_font(FONT_ARRAY_SIZE)
    integer(c_int), bind(C, name="assets_C059_Bold_ttf_len") :: text_font_len
    type(font_type) :: c059_bold

contains

    subroutine load_assets()
        implicit none
        type(image_type) :: img
        integer(c_int) :: codepoints(95), i
                
        ! Logo 
        img = load_image_from_memory(f_c_str(".png"), logo_png(1), logo_png_len)
        logo_texture = load_texture_from_image(img)
        call unload_image(img)

        ! Font 
        codepoints = [(32 + i, i = 0, 94)]
          c059_bold = load_font_from_memory(f_c_str(".ttf"), text_font(1), text_font_len, & 
            40, codepoints, size(codepoints))
    end subroutine load_assets

    subroutine unload_assets()
        implicit none
        call unload_texture(logo_texture)
        call unload_font(c059_bold)
    end subroutine unload_assets

end module assets_module
