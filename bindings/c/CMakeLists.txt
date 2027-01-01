# The C interface with the engine as one library:
#   cmake -S bindings/c -B build && cmake --build build -j 4 && cmake --install build --prefix <where>
# BUILD_SHARED_LIBS=OFF makes a static one. Eigen comes from YARF_EIGEN, a directory with Eigen/Dense, or else from the R package RcppEigen.
cmake_minimum_required(VERSION 3.18)
project(yarf LANGUAGES C CXX)
include(GNUInstallDirs)

option(BUILD_SHARED_LIBS "Build a shared library" ON)
if(NOT CMAKE_BUILD_TYPE AND NOT CMAKE_CONFIGURATION_TYPES)
  set(CMAKE_BUILD_TYPE Release CACHE STRING "Build type" FORCE)
endif()
set(CMAKE_CXX_STANDARD 17)
set(CMAKE_CXX_STANDARD_REQUIRED ON)
set(CMAKE_CXX_EXTENSIONS OFF)
set(CMAKE_POSITION_INDEPENDENT_CODE ON)

set(YARF_EIGEN "" CACHE PATH "The directory with Eigen/Dense")
if(NOT YARF_EIGEN)
  execute_process(COMMAND Rscript -e "cat(system.file('include', package = 'RcppEigen'))" OUTPUT_VARIABLE YARF_EIGEN ERROR_QUIET)
endif()
if(NOT EXISTS "${YARF_EIGEN}/Eigen/Dense")
  message(FATAL_ERROR "Eigen was not found: set YARF_EIGEN or install the R package RcppEigen")
endif()

find_package(Threads REQUIRED)
set(YARF_ENGINE ${CMAKE_CURRENT_SOURCE_DIR}/../engine)
set(YARF_CPP ${CMAKE_CURRENT_SOURCE_DIR}/../cpp)
file(GLOB YARF_SOURCES CONFIGURE_DEPENDS ${YARF_ENGINE}/src/yarf_*.cpp ${YARF_CPP}/yarf_*.cpp)
add_library(yarf ${YARF_SOURCES} ${YARF_ENGINE}/src/yarf_quickjs.c yarf_c.cpp)
set_target_properties(yarf PROPERTIES C_STANDARD 11 PUBLIC_HEADER ${CMAKE_CURRENT_SOURCE_DIR}/yarf.h C_VISIBILITY_PRESET hidden CXX_VISIBILITY_PRESET hidden VISIBILITY_INLINES_HIDDEN ON)
target_include_directories(yarf PUBLIC $<BUILD_INTERFACE:${CMAKE_CURRENT_SOURCE_DIR}> $<INSTALL_INTERFACE:${CMAKE_INSTALL_INCLUDEDIR}>
  PRIVATE ${YARF_CPP} ${YARF_ENGINE}/src ${YARF_ENGINE}/include)
target_include_directories(yarf SYSTEM PRIVATE ${YARF_EIGEN})
target_compile_definitions(yarf PRIVATE EIGEN_NO_DEBUG)
if(BUILD_SHARED_LIBS)
  target_compile_definitions(yarf PRIVATE YARF_BUILD_SHARED)
endif()
target_link_libraries(yarf PRIVATE Threads::Threads ${CMAKE_DL_LIBS})
if(NOT MSVC)
  target_link_libraries(yarf PRIVATE m)
endif()

install(TARGETS yarf
  LIBRARY DESTINATION ${CMAKE_INSTALL_LIBDIR}
  ARCHIVE DESTINATION ${CMAKE_INSTALL_LIBDIR}
  RUNTIME DESTINATION ${CMAKE_INSTALL_BINDIR}
  PUBLIC_HEADER DESTINATION ${CMAKE_INSTALL_INCLUDEDIR})
# for custom functions in C++, which also need Eigen
install(FILES ${YARF_ENGINE}/include/YARF.h ${YARF_ENGINE}/include/YARF_eigen.h DESTINATION ${CMAKE_INSTALL_INCLUDEDIR}/yarf)
