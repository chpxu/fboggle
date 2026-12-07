module assets_module
    use raylib
    use raylib_util
    use, intrinsic :: iso_c_binding, only: c_int8_t, c_int, c_char
    implicit none(type, external)
    private
    public :: logo_texture, load_assets, unload_assets

    integer, parameter :: LOGO_SIZE = 51363

    character(kind=c_char), target, bind(C, name="src_fboggle2_png") :: logo_png(LOGO_SIZE)
    integer(c_int), bind(C, name="src_fboggle2_png_len") :: logo_png_len

    type(texture2d_type), save :: logo_texture

contains

    subroutine load_assets()
        implicit none
        type(image_type) :: img
        img = load_image_from_memory(f_c_str(".png"), logo_png(1), logo_png_len)
        logo_texture = load_texture_from_image(img)
        call unload_image(img)
    end subroutine

    subroutine unload_assets()
        implicit none
        call unload_texture(logo_texture)
    end subroutine

end module assets_module
