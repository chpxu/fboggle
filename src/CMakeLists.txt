set(CMAKE_RUNTIME_OUTPUT_DIRECTORY "${CMAKE_SOURCE_DIR}/bin")

add_library(boggle)
target_sources(
    boggle PRIVATE global_module.f90 search_module.f90 read_module.f90
                   char_module.f90 words_module.f90 randgrid_module.f90 default_module.f90)
target_compile_options(
    boggle PRIVATE
    "$<$<CONFIG:Debug>:${BOGGLE_DEBUG_FLAGS}>"
    "$<$<CONFIG:Release>:${BOGGLE_RELEASE_FLAGS}>")
set_target_properties(boggle PROPERTIES Fortran_MODULE_DIRECTORY
                                        "${CMAKE_BINARY_DIR}/modules")
target_include_directories(boggle PUBLIC "${CMAKE_BINARY_DIR}/modules")

add_executable(fboggle boggle.f90)
target_link_libraries(fboggle PRIVATE boggle)

add_executable(bogglegame bogglegame.f90)
target_link_libraries(
    bogglegame
    PRIVATE boggle fortran-raylib::fortran-raylib # provides raylib.mod and
                                                  # links raylib
)
target_sources(bogglegame PRIVATE screen_module.f90 ui_module.f90 message_module.f90 nghbr_module.f90 tile_module.f90 key_module.f90)

add_library(assets_mod STATIC ${CMAKE_SOURCE_DIR}/includes/fbogglelogo.c ${CMAKE_SOURCE_DIR}/includes/C059-Bold.c)
target_include_directories(assets_mod PRIVATE ${CMAKE_SOURCE_DIR}/includes)

target_sources(bogglegame PRIVATE assets_module.f90)
target_link_libraries(bogglegame PRIVATE assets_mod)
