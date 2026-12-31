!> @defgroup FH5IM Fortran High Level Images (H5IM) Interface
!!
!! @see H5IM, C-HL API
!!
!! @see @ref H5IM_UG, User Guide
!!

!> @ingroup FH5IM
!!
!! @brief This module contains Fortran interfaces for H5IM.
!
! * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
!   Copyright by The HDF Group.                                               *
!   All rights reserved.                                                      *
!                                                                             *
!   This file is part of HDF5.  The full HDF5 copyright notice, including     *
!   terms governing use, modification, and redistribution, is contained in    *
!   the LICENSE file, which can be found at the root of the source code       *
!   distribution tree, or in https://www.hdfgroup.org/licenses.               *
!   If you do not have access to either file, you may request a copy from     *
!   help@hdfgroup.org.                                                        *
! * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
!       _____ __  __ _____   ____  _____ _______       _   _ _______
!      |_   _|  \/  |  __ \ / __ \|  __ \__   __|/\   | \ | |__   __|
! ****   | | | \  / | |__) | |  | | |__) | | |  /  \  |  \| |  | |    ****
! ****   | | | |\/| |  ___/| |  | |  _  /  | | / /\ \ | . ` |  | |    ****
! ****  _| |_| |  | | |    | |__| | | \ \  | |/ ____ \| |\  |  | |    ****
!      |_____|_|  |_|_|     \____/|_|  \_\ |_/_/    \_\_| \_|  |_|
!
!  If you add a new function here then you MUST add the function name to the
!  Windows dll file 'hdf5_hl_fortrandll.def.in' in the hl/fortran/src directory.
!  This is needed for Windows based operating systems.
!

MODULE H5IM
  USE, INTRINSIC :: ISO_C_BINDING
  USE h5fortran_types
  USE hdf5
CONTAINS

!>
!! \ingroup FH5IM
!!
!! \brief Creates and writes an image an 8 bit image
!!
!! \param loc_id    Location identifier. The identifier may be that of a file or group.
!! \param dset_name The name of the dataset to create.
!! \param width	    The width of the image.
!! \param height    The height of the image
!! \param buf       Buffer with data to be written to the dataset
!! \param errcode   \fortran_error
!!
!! See C API: @ref H5IMmake_image_8bit()
!!
  SUBROUTINE h5immake_image_8bit_f(loc_id,&
       dset_name,&
       width,&
       height,&
       buf,&
       errcode )

    IMPLICIT NONE

    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(len=*), INTENT(in) :: dset_name
    INTEGER(hsize_t), INTENT(in) :: width
    INTEGER(hsize_t), INTENT(in) :: height
    INTEGER, INTENT(in), DIMENSION(*) :: buf
    INTEGER :: errcode

    INTERFACE
       INTEGER(C_INT) FUNCTION H5IMmake_image_8bitf(loc_id, dset_name, width, height, buf) &
            BIND(C, NAME='H5IMmake_image_8bitf')
         IMPORT :: C_INT, C_CHAR
         IMPORT :: HID_T, HSIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: dset_name
         INTEGER(HSIZE_T), VALUE :: width
         INTEGER(HSIZE_T), VALUE :: height
         INTEGER, DIMENSION(*) :: buf
       END FUNCTION H5IMmake_image_8bitf
    END INTERFACE

    errcode = INT(H5IMmake_image_8bitf(loc_id, TRIM(dset_name)//C_NULL_CHAR, width, height, buf))

  END SUBROUTINE h5immake_image_8bit_f

!>
!! \ingroup FH5IM
!!
!! \brief Reads image data from disk.
!!
!! \param loc_id    Location identifier. The identifier may be that of a file or group.
!! \param dset_name The name of the dataset to create.
!! \param buf       Buffer with data to store the image.
!! \param errcode   \fortran_error
!!
!! See C API: @ref H5IMread_image()
!!
  SUBROUTINE h5imread_image_f(loc_id,&
       dset_name,&
       buf,&
       errcode )

    IMPLICIT NONE

    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(len=*), INTENT(in) :: dset_name
    INTEGER, INTENT(inout), DIMENSION(*) :: buf
    INTEGER :: errcode

    INTERFACE
       INTEGER(C_INT) FUNCTION H5IMread_imagef(loc_id, dset_name, buf) &
            BIND(C, NAME='H5IMread_imagef')
         IMPORT :: C_INT, C_CHAR
         IMPORT :: HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: dset_name
         INTEGER, DIMENSION(*) :: buf
       END FUNCTION H5IMread_imagef
    END INTERFACE

    errcode = INT(H5IMread_imagef(loc_id, TRIM(dset_name)//C_NULL_CHAR, buf))

  END SUBROUTINE h5imread_image_f

!>
!! \ingroup FH5IM
!!
!! \brief Creates and writes an image a 24 bit image.
!!
!! \param loc_id    Location identifier. The identifier may be that of a file or group.
!! \param dset_name The name of the dataset to create.
!! \param width     The width of the image.
!! \param height    The height of the image.
!! \param il        String defining the interlace mode.
!! \param buf       Buffer with data to be written to the dataset.
!! \param errcode   \fortran_error
!!
!! See C API: @ref H5IMmake_image_24bit()
!!
  SUBROUTINE h5immake_image_24bit_f(loc_id, dset_name, width, height, il, buf, errcode)

    IMPLICIT NONE

    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(len=*), INTENT(in) :: dset_name
    INTEGER(hsize_t), INTENT(in) :: width
    INTEGER(hsize_t), INTENT(in) :: height
    CHARACTER(len=*), INTENT(in) :: il
    INTEGER, INTENT(in), DIMENSION(*) :: buf
    INTEGER :: errcode

    INTERFACE
       INTEGER(C_INT) FUNCTION H5IMmake_image_24bitf(loc_id, dset_name, width, height, il, buf) &
            BIND(C, NAME='H5IMmake_image_24bitf')
         IMPORT :: C_INT, C_CHAR
         IMPORT :: HID_T, HSIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: dset_name
         INTEGER(HSIZE_T), VALUE :: width
         INTEGER(HSIZE_T), VALUE :: height
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: il
         INTEGER, DIMENSION(*) :: buf
       END FUNCTION H5IMmake_image_24bitf
    END INTERFACE

    errcode = INT(H5IMmake_image_24bitf(loc_id, TRIM(dset_name)//C_NULL_CHAR, width, height, TRIM(il)//C_NULL_CHAR, buf))

  END SUBROUTINE h5immake_image_24bit_f

!>
!! \ingroup FH5IM
!!
!! \brief Gets information about an image dataset (dimensions, interlace mode and number of associated palettes).
!!
!! \param loc_id    Location identifier. The identifier may be that of a file or group.
!! \param dset_name The name of the dataset.
!! \param width     The width of the image.
!! \param height    The height of the image.
!! \param planes    The number of color planes of the image.
!! \param interlace The interlace mode of the image.
!! \param npals     The number of palettes associated to the image.
!! \param errcode   \fortran_error
!!
!! See C API: @ref H5IMget_image_info()
!!
  SUBROUTINE h5imget_image_info_f(loc_id,&
       dset_name,&
       width,&
       height,&
       planes,&
       interlace,&
       npals,&
       errcode )

    IMPLICIT NONE

    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(len=*), INTENT(in) :: dset_name
    INTEGER(hsize_t), INTENT(inout) :: width
    INTEGER(hsize_t), INTENT(inout) :: height
    INTEGER(hsize_t), INTENT(inout) :: planes
    INTEGER(hsize_t), INTENT(inout) :: npals
    CHARACTER(len=*), INTENT(inout) :: interlace
    INTEGER :: errcode

    ! The C API copies the stored interlace mode without a length, so leave room for it
    CHARACTER(LEN=1,KIND=C_CHAR), DIMENSION(1:MAX(LEN(interlace)+1, 256)) :: c_interlace
    INTEGER(HSIZE_T) :: c_width, c_height, c_planes
    INTEGER(HSSIZE_T) :: c_npals
    INTEGER :: i

    INTERFACE
       INTEGER(C_INT) FUNCTION H5IMget_image_info(loc_id, dset_name, width, height, planes, interlace, npals) &
            BIND(C, NAME='H5IMget_image_info')
         IMPORT :: C_INT, C_CHAR
         IMPORT :: HID_T, HSIZE_T, HSSIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: dset_name
         INTEGER(HSIZE_T) :: width
         INTEGER(HSIZE_T) :: height
         INTEGER(HSIZE_T) :: planes
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: interlace
         INTEGER(HSSIZE_T) :: npals
       END FUNCTION H5IMget_image_info
    END INTERFACE

    c_interlace(:) = C_NULL_CHAR

    errcode = INT(H5IMget_image_info(loc_id, TRIM(dset_name)//C_NULL_CHAR, c_width, c_height, c_planes, c_interlace, c_npals))
    IF(errcode .LT. 0) RETURN

    width  = c_width
    height = c_height
    planes = c_planes
    npals  = INT(c_npals, HSIZE_T)

    interlace = ' '
    DO i = 1, LEN(interlace)
       IF(c_interlace(i) .EQ. C_NULL_CHAR) EXIT
       interlace(i:i) = c_interlace(i)
    ENDDO

  END SUBROUTINE h5imget_image_info_f

!>
!! \ingroup FH5IM
!!
!! \brief Inquires if a dataset is an image.
!!
!! \param loc_id    Location identifier. The identifier may be that of a file or group.
!! \param dset_name The name of the dataset.
!!
!! See C API: @ref H5IMis_image()
!!
  INTEGER FUNCTION h5imis_image_f(loc_id, dset_name)

    IMPLICIT NONE

    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(len=*), INTENT(in) :: dset_name

    INTERFACE
       INTEGER(C_INT) FUNCTION H5IMis_image(loc_id, dset_name) &
            BIND(C, NAME='H5IMis_image')
         IMPORT :: C_INT, C_CHAR
         IMPORT :: HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: dset_name
       END FUNCTION H5IMis_image
    END INTERFACE

    h5imis_image_f = INT(H5IMis_image(loc_id, TRIM(dset_name)//C_NULL_CHAR))

  END FUNCTION h5imis_image_f

!>
!! \ingroup FH5IM
!!
!! \brief Creates and writes a palette
!!
!! \param loc_id   Location identifier. The identifier may be that of a file or group.
!! \param pal_name The name of the palette.
!! \param pal_dims An array of the size of the palette dimensions.
!! \param pal_data Buffer with data to be written to the dataset.
!! \param errcode  \fortran_error
!!
!! See C API: @ref H5IMmake_palette()
!!
  SUBROUTINE h5immake_palette_f(loc_id,&
       pal_name,&
       pal_dims,&
       pal_data,&
       errcode )

    IMPLICIT NONE

    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(len=*), INTENT(in) :: pal_name
    INTEGER(hsize_t), INTENT(in), DIMENSION(*) :: pal_dims
    INTEGER, INTENT(in), DIMENSION(*) :: pal_data
    INTEGER :: errcode

    INTERFACE
       INTEGER(C_INT) FUNCTION H5IMmake_palettef(loc_id, pal_name, pal_dims, pal_data) &
            BIND(C, NAME='H5IMmake_palettef')
         IMPORT :: C_INT, C_CHAR
         IMPORT :: HID_T, HSIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: pal_name
         INTEGER(HSIZE_T), DIMENSION(*) :: pal_dims
         INTEGER, DIMENSION(*) :: pal_data
       END FUNCTION H5IMmake_palettef
    END INTERFACE

    errcode = INT(H5IMmake_palettef(loc_id, TRIM(pal_name)//C_NULL_CHAR, pal_dims, pal_data))

  END SUBROUTINE h5immake_palette_f

!>
!! \ingroup FH5IM
!!
!! \brief This function attaches a palette to an existing image dataset.
!!
!! \param loc_id     Location identifier. The identifier may be that of a file or group.
!! \param image_name The name of the dataset to attach the palette to.
!! \param pal_name   The name of the palette.
!! \param errcode    \fortran_error
!!
!! See C API: @ref H5IMlink_palette()
!!
  SUBROUTINE h5imlink_palette_f(loc_id,&
       image_name,&
       pal_name,&
       errcode )

    IMPLICIT NONE

    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(len=*), INTENT(in) :: image_name
    CHARACTER(len=*), INTENT(in) :: pal_name
    INTEGER :: errcode

    INTERFACE
       INTEGER(C_INT) FUNCTION H5IMlink_palette(loc_id, image_name, pal_name) &
            BIND(C, NAME='H5IMlink_palette')
         IMPORT :: C_INT, C_CHAR
         IMPORT :: HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: image_name
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: pal_name
       END FUNCTION H5IMlink_palette
    END INTERFACE

    errcode = INT(H5IMlink_palette(loc_id, TRIM(image_name)//C_NULL_CHAR, TRIM(pal_name)//C_NULL_CHAR))

  END SUBROUTINE h5imlink_palette_f

!>
!! \ingroup FH5IM
!!
!! \brief This function detaches a palette to an existing image dataset.
!!
!! \param loc_id     Location identifier. The identifier may be that of a file or group.
!! \param image_name The name of the image dataset.
!! \param pal_name   The name of the palette.
!! \param errcode    \fortran_error
!!
!! See C API: @ref H5IMunlink_palette()
!!
  SUBROUTINE h5imunlink_palette_f(loc_id,&
       image_name,&
       pal_name,&
       errcode )

    IMPLICIT NONE

    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(len=*), INTENT(in) :: image_name
    CHARACTER(len=*), INTENT(in) :: pal_name
    INTEGER :: errcode

    INTERFACE
       INTEGER(C_INT) FUNCTION H5IMunlink_palette(loc_id, image_name, pal_name) &
            BIND(C, NAME='H5IMunlink_palette')
         IMPORT :: C_INT, C_CHAR
         IMPORT :: HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: image_name
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: pal_name
       END FUNCTION H5IMunlink_palette
    END INTERFACE

    errcode = INT(H5IMunlink_palette(loc_id, TRIM(image_name)//C_NULL_CHAR, TRIM(pal_name)//C_NULL_CHAR))

  END SUBROUTINE h5imunlink_palette_f

!>
!! \ingroup FH5IM
!!
!! \brief Gets the number of palettes associated to an image.
!!
!! \param loc_id     Location identifier. The identifier may be that of a file or group.
!! \param image_name The name of the image dataset.
!! \param npals      The number of palettes.
!! \param errcode    \fortran_error
!!
!! See C API: @ref H5IMget_npalettes()
!!
  SUBROUTINE h5imget_npalettes_f(loc_id,&
       image_name,&
       npals,&
       errcode )

    IMPLICIT NONE

    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(len=*), INTENT(in) :: image_name
    INTEGER(hsize_t), INTENT(inout) :: npals
    INTEGER :: errcode

    INTEGER(HSSIZE_T) :: c_npals

    INTERFACE
       INTEGER(C_INT) FUNCTION H5IMget_npalettes(loc_id, image_name, npals) &
            BIND(C, NAME='H5IMget_npalettes')
         IMPORT :: C_INT, C_CHAR
         IMPORT :: HID_T, HSSIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: image_name
         INTEGER(HSSIZE_T) :: npals
       END FUNCTION H5IMget_npalettes
    END INTERFACE

    errcode = INT(H5IMget_npalettes(loc_id, TRIM(image_name)//C_NULL_CHAR, c_npals))
    IF(errcode .LT. 0) RETURN

    npals = INT(c_npals, HSIZE_T)

  END SUBROUTINE h5imget_npalettes_f

!>
!! \ingroup FH5IM
!!
!! \brief Gets information about a palette dataset (dimensions).
!!
!! \param loc_id     Location identifier. The identifier may be that of a file or group.
!! \param image_name The name of the image dataset.
!! \param pal_number The zero based index that identifies the palette.
!! \param pal_dims   The dimensions of the palette dataset.
!! \param  errcode   \fortran_error
!!
!! See C API: @ref H5IMget_palette_info()
!!
  SUBROUTINE h5imget_palette_info_f(loc_id,&
       image_name,&
       pal_number,&
       pal_dims,&
       errcode )

    IMPLICIT NONE

    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(len=*), INTENT(in) :: image_name
    INTEGER, INTENT(in) :: pal_number
    INTEGER(hsize_t), DIMENSION(*), INTENT(inout) :: pal_dims
    INTEGER :: errcode

    INTERFACE
       INTEGER(C_INT) FUNCTION H5IMget_palette_info(loc_id, image_name, pal_number, pal_dims) &
            BIND(C, NAME='H5IMget_palette_info')
         IMPORT :: C_INT, C_CHAR
         IMPORT :: HID_T, HSIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: image_name
         INTEGER(C_INT), VALUE :: pal_number
         INTEGER(HSIZE_T), DIMENSION(*) :: pal_dims
       END FUNCTION H5IMget_palette_info
    END INTERFACE

    errcode = INT(H5IMget_palette_info(loc_id, TRIM(image_name)//C_NULL_CHAR, INT(pal_number, C_INT), pal_dims))

  END SUBROUTINE h5imget_palette_info_f

!>
!! \ingroup FH5IM
!!
!! \brief Gets the palette dataset
!!
!! \param loc_id     Location identifier. The identifier may be that of a file or group.
!! \param image_name The name of the image dataset.
!! \param pal_number The zero based index that identifies the palette.
!! \param pal_data   The palette dataset.
!! \param errcode    \fortran_error
!!
!! See C API: @ref H5IMget_palette_info()
!!
  SUBROUTINE h5imget_palette_f(loc_id,&
       image_name,&
       pal_number,&
       pal_data,&
       errcode )

    IMPLICIT NONE

    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(len=*), INTENT(in) :: image_name
    INTEGER, INTENT(in) :: pal_number
    INTEGER, INTENT(inout), DIMENSION(*) :: pal_data
    INTEGER :: errcode

    INTERFACE
       INTEGER(C_INT) FUNCTION H5IMget_palettef(loc_id, image_name, pal_number, pal_data) &
            BIND(C, NAME='H5IMget_palettef')
         IMPORT :: C_INT, C_CHAR
         IMPORT :: HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: image_name
         INTEGER(C_INT), VALUE :: pal_number
         INTEGER, DIMENSION(*) :: pal_data
       END FUNCTION H5IMget_palettef
    END INTERFACE

    errcode = INT(H5IMget_palettef(loc_id, TRIM(image_name)//C_NULL_CHAR, INT(pal_number, C_INT), pal_data))

  END SUBROUTINE h5imget_palette_f

!>
!! \ingroup FH5IM
!!
!! \brief Inquires if a dataset is a palette. Returns zero (false), a positive (true) or a negative (failure) value.
!!
!! \param loc_id    Location identifier. The identifier may be that of a file or group.
!! \param dset_name The name of the dataset.
!!
!! See C API: @ref H5IMis_palette()
!!
  INTEGER FUNCTION h5imis_palette_f(loc_id, dset_name)

    IMPLICIT NONE

    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(len=*), INTENT(in) :: dset_name

    INTERFACE
       INTEGER(C_INT) FUNCTION H5IMis_palette(loc_id, dset_name) &
            BIND(C, NAME='H5IMis_palette')
         IMPORT :: C_INT, C_CHAR
         IMPORT :: HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: dset_name
       END FUNCTION H5IMis_palette
    END INTERFACE

    h5imis_palette_f = INT(H5IMis_palette(loc_id, TRIM(dset_name)//C_NULL_CHAR))

  END FUNCTION h5imis_palette_f

END MODULE H5IM

