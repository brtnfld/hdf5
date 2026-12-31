!> @defgroup FH5DS Fortran High Level Dimension Scales (H5DS) Interface
!!
!! @see H5DS, C-HL API
!!
!! @see @ref H5DS_UG, User Guide
!!

!> @ingroup FH5DS
!!
!! @brief This module contains Fortran interfaces for H5DS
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

MODULE H5DS

  USE, INTRINSIC :: ISO_C_BINDING, ONLY : C_PTR, C_CHAR, C_INT, C_FLOAT, C_DOUBLE, C_LOC, C_NULL_CHAR, C_NULL_PTR
  USE h5fortran_types
  USE hdf5

CONTAINS

!>
!! \ingroup FH5DS
!!
!! \brief Convert dataset \p dsid to a dimension scale, with optional name, \p dimname.
!!
!! \param dsid    The dataset to be made a Dimemsion Scale.
!! \param errcode \fortran_error
!! \param dimname The dimension name
!!
!! See C API: @ref H5DSset_scale()
!!
  SUBROUTINE H5DSset_scale_f( dsid, errcode, dimname)

    IMPLICIT NONE

    INTEGER(hid_t),   INTENT(in) :: dsid
    CHARACTER(LEN=*), INTENT(in), OPTIONAL :: dimname
    INTEGER :: errcode

    CHARACTER(LEN=:,KIND=C_CHAR), ALLOCATABLE, TARGET :: c_dimname
    TYPE(C_PTR) :: c_dimname_ptr

    INTERFACE
       INTEGER(C_INT) FUNCTION H5DSset_scale(dsid, dimname) BIND(C, NAME='H5DSset_scale')
         IMPORT :: C_INT, C_PTR, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: dsid
         TYPE(C_PTR), VALUE :: dimname
       END FUNCTION H5DSset_scale
    END INTERFACE

    ! A NULL name makes the library omit the scale's NAME attribute
    c_dimname_ptr = C_NULL_PTR
    IF(PRESENT(dimname))THEN
       IF(LEN(dimname) .NE. 0)THEN
          ALLOCATE(CHARACTER(LEN=LEN_TRIM(dimname)+1,KIND=C_CHAR) :: c_dimname)
          c_dimname = TRIM(dimname)//C_NULL_CHAR
          c_dimname_ptr = C_LOC(c_dimname)
       ENDIF
    ENDIF

    errcode = INT(H5DSset_scale(dsid, c_dimname_ptr))

  END SUBROUTINE H5DSset_scale_f

!>
!! \ingroup FH5DS
!!
!! \brief Attach dimension scale dsid to dimension \p idx of dataset \p did.
!!
!! \param did     The dataset.
!! \param dsid    The scale to be attached.
!! \param idx     The dimension of \p did that \p dsid is associated with.
!! \param errcode \fortran_error
!!
!! See C API: @ref H5DSattach_scale()
!!
  SUBROUTINE H5DSattach_scale_f( did, dsid, idx, errcode)

    IMPLICIT NONE

    INTEGER(hid_t), INTENT(in) :: did
    INTEGER(hid_t), INTENT(in) :: dsid
    INTEGER       , INTENT(in) :: idx
    INTEGER                    :: errcode

    INTERFACE
       INTEGER(C_INT) FUNCTION H5DSattach_scale(did, dsid, idx) BIND(C, NAME='H5DSattach_scale')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: did
         INTEGER(HID_T), VALUE :: dsid
         INTEGER(C_INT), VALUE :: idx
       END FUNCTION H5DSattach_scale
    END INTERFACE

    ! C dimensions start at 0
    errcode = INT(H5DSattach_scale(did, dsid, INT(idx, C_INT) - 1_C_INT))

  END SUBROUTINE H5DSattach_scale_f

!>
!! \ingroup FH5DS
!!
!! \brief Detach dimension scale dsid from the dimension idx of dataset \p did.
!!
!! \param did     The dataset.
!! \param dsid    The scale to be detached.
!! \param idx     The dimension of \p did to detach.
!! \param errcode \fortran_error
!!

!! See C API: @ref H5DSdetach_scale()
!!
  SUBROUTINE H5DSdetach_scale_f( did, dsid, idx, errcode)

    IMPLICIT NONE

    INTEGER(hid_t), INTENT(in) :: did
    INTEGER(hid_t), INTENT(in) :: dsid
    INTEGER       , INTENT(in) :: idx
    INTEGER                    :: errcode

    INTERFACE
       INTEGER(C_INT) FUNCTION H5DSdetach_scale(did, dsid, idx) BIND(C, NAME='H5DSdetach_scale')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: did
         INTEGER(HID_T), VALUE :: dsid
         INTEGER(C_INT), VALUE :: idx
       END FUNCTION H5DSdetach_scale
    END INTERFACE

    ! C dimensions start at 0
    errcode = INT(H5DSdetach_scale(did, dsid, INT(idx, C_INT) - 1_C_INT))

  END SUBROUTINE H5DSdetach_scale_f

!>
!! \ingroup FH5DS
!!
!! \brief Report if dimension scale dsid is currently attached to dimension idx of dataset did.
!!
!! \param did         The dataset.
!! \param dsid        The scale to be attached.
!! \param idx         The dimension of \p did that \p dsid is associated with.
!! \param is_attached If dimension scale \p dsid is currently attached to dimension \p idx of dataset \p did.
!! \param errcode     \fortran_error
!!
!! See C API: @ref H5DSis_attached()
!!
  SUBROUTINE H5DSis_attached_f( did, dsid, idx, is_attached, errcode)

    IMPLICIT NONE

    INTEGER(hid_t), INTENT(in)  :: did
    INTEGER(hid_t), INTENT(in)  :: dsid
    INTEGER       , INTENT(in)  :: idx
    LOGICAL       , INTENT(out) :: is_attached
    INTEGER                     :: errcode
    INTEGER(C_INT)              :: c_is_attached

    INTERFACE
       INTEGER(C_INT) FUNCTION H5DSis_attached(did, dsid, idx) BIND(C, NAME='H5DSis_attached')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: did
         INTEGER(HID_T), VALUE :: dsid
         INTEGER(C_INT), VALUE :: idx
       END FUNCTION H5DSis_attached
    END INTERFACE

    ! C dimensions start at 0
    c_is_attached = H5DSis_attached(did, dsid, INT(idx, C_INT) - 1_C_INT)

    is_attached = c_is_attached .GT. 0_C_INT
    errcode = 0
    IF(c_is_attached .LT. 0_C_INT) errcode = -1

  END SUBROUTINE H5DSis_attached_f

!
! H5DSiterate_scales: Implement in  F2003
!
!>
!! \ingroup FH5DS
!!
!! \brief Determines whether \p did is a Dimension Scale.
!!
!! \param did         The data set to query.
!! \param is_scale    If is a Dimension Scale.
!! \param errcode     \fortran_error
!!
!! See C API: @ref H5DSis_scale()
!!
  SUBROUTINE H5DSis_scale_f( did, is_scale, errcode)

    IMPLICIT NONE

    INTEGER(hid_t), INTENT(in)  :: did
    LOGICAL       , INTENT(out) :: is_scale
    INTEGER       , INTENT(out) :: errcode
    INTEGER(C_INT)              :: c_is_scale

    INTERFACE
       INTEGER(C_INT) FUNCTION H5DSis_scale(did) BIND(C, NAME='H5DSis_scale')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: did
       END FUNCTION H5DSis_scale
    END INTERFACE

    c_is_scale = H5DSis_scale(did)

    is_scale = c_is_scale .GT. 0_C_INT
    errcode = 0
    IF(c_is_scale .LT. 0_C_INT) errcode = -1

  END SUBROUTINE H5DSis_scale_f

!>
!! \ingroup FH5DS
!!
!! \brief Set label for the dimension \p idx of \p did to the value \p label.
!!
!! \param did     The data set.
!! \param idx     The dimension.
!! \param label   The label.
!! \param errcode \fortran_error
!!
!! See C API: @ref H5DSset_label()
!!
  SUBROUTINE H5DSset_label_f( did, idx, label, errcode)

    IMPLICIT NONE

    INTEGER(hid_t),   INTENT(in) :: did
    INTEGER       ,   INTENT(in) :: idx
    CHARACTER(LEN=*), INTENT(in) :: label
    INTEGER :: errcode

    INTERFACE
       INTEGER(C_INT) FUNCTION H5DSset_label(did, idx, label) BIND(C, NAME='H5DSset_label')
         IMPORT :: C_CHAR, C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: did
         INTEGER(C_INT), VALUE :: idx
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: label
       END FUNCTION H5DSset_label
    END INTERFACE

    ! C dimensions start at 0
    errcode = INT(H5DSset_label(did, INT(idx, C_INT) - 1_C_INT, TRIM(label)//C_NULL_CHAR))

  END SUBROUTINE H5DSset_label_f

!>
!! \ingroup FH5DS
!!
!! \brief Read the \p label for dimension \p idx of \p did into buffer \p label.
!!
!! \param did     The dataset.
!! \param idx     The dimension.
!! \param label   The label.
!! \param size    The length of the \p label buffer.
!! \param errcode \fortran_error
!!
!! See C API: @ref H5DSget_label()
!!
  SUBROUTINE H5DSget_label_f( did, idx, label, size, errcode)

    IMPLICIT NONE

    INTEGER(hid_t),   INTENT(in)    :: did
    INTEGER       ,   INTENT(in)    :: idx
    CHARACTER(LEN=*), INTENT(INOUT) :: label
    INTEGER(size_t) , INTENT(INOUT) :: size
    INTEGER :: errcode
    INTEGER(C_INT) :: c_idx
    INTEGER(SIZE_T) :: label_size

    INTERFACE
       INTEGER(SIZE_T) FUNCTION H5DSget_label(did, idx, label, size) &
            BIND(C, NAME='H5DSget_label')
         IMPORT :: C_CHAR, C_INT, HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: did
         INTEGER(C_INT), VALUE :: idx
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: label
         INTEGER(SIZE_T), VALUE :: size
       END FUNCTION H5DSget_label
    END INTERFACE

    c_idx = INT(idx, C_INT) - 1_C_INT
    label_size = H5DSget_label(did, c_idx, label, size + 1_SIZE_T)

    IF (label_size < 0_SIZE_T) THEN
       errcode = -1
    ELSE
       size = INT(label_size, SIZE_T) ! Don't subtract '1'  because H5DSget_label doesn't include the
                                      ! trailing NULL in the length calculation, Ref. HDFFV-7596
       errcode = 0
       ! Replace C null terminator and pad remainder with Fortran blanks
       IF (size < INT(LEN(label), SIZE_T)) label(size+1:) = ' '
    END IF

  END SUBROUTINE H5DSget_label_f

!>
!! \ingroup FH5DS
!!
!! \brief Read the name of scale \p did into buffer name.
!!
!! \param did     Dimension scale identifier.
!! \param name    Buffer to contain the returned name.
!! \param size    Size in bytes, of the name buffer.
!! \param errcode \fortran_error
!!
!! See C API: @ref H5DSget_scale_name()
!!
  SUBROUTINE H5DSget_scale_name_f(did, name, size, errcode)

    IMPLICIT NONE

    INTEGER(hid_t),   INTENT(in) :: did
    CHARACTER(LEN=*), INTENT(INOUT) :: name
    INTEGER(size_t) , INTENT(INOUT) :: size
    INTEGER :: errcode

    CHARACTER(LEN=1,KIND=C_CHAR), DIMENSION(1:size+1) :: c_name
    INTEGER(SIZE_T) :: name_size, i

    INTERFACE
       INTEGER(SIZE_T) FUNCTION H5DSget_scale_name(did, name, size) BIND(C, NAME='H5DSget_scale_name')
         IMPORT :: C_CHAR, HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: did
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: name
         INTEGER(SIZE_T), VALUE :: size
       END FUNCTION H5DSget_scale_name
    END INTERFACE

    c_name(1) = C_NULL_CHAR
    name_size = H5DSget_scale_name(did, c_name, size + 1_SIZE_T)
    IF(name_size .LT. 0_SIZE_T)THEN
       errcode = -1
       RETURN
    ENDIF

    name = ' '
    DO i = 1, MIN(size, INT(LEN(name), SIZE_T))
       IF(c_name(i) .EQ. C_NULL_CHAR) EXIT
       name(i:i) = c_name(i)
    ENDDO

    size = name_size
    errcode = 0

  END SUBROUTINE H5DSget_scale_name_f

!>
!! \ingroup FH5DS
!!
!! \brief Determines how many Dimension Scales are attached to dimension idx of \p did.
!!
!! \param did        The dataset to query.
!! \param idx        The dimension of \p did to query.
!! \param num_scales Number of Dimension Scales associated with \p did.
!! \param errcode    \fortran_error
!!
!! See C API: @ref H5DSget_num_scales()
!!
  SUBROUTINE H5DSget_num_scales_f( did, idx, num_scales, errcode)

    IMPLICIT NONE
    INTEGER(hid_t), INTENT(in)  :: did
    INTEGER       , INTENT(in)  :: idx
    INTEGER       , INTENT(INOUT) :: num_scales
    INTEGER                     :: errcode

    INTERFACE
       INTEGER(C_INT) FUNCTION H5DSget_num_scales(did, idx) BIND(C, NAME='H5DSget_num_scales')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: did
         INTEGER(C_INT), VALUE :: idx
       END FUNCTION H5DSget_num_scales
    END INTERFACE

    ! C dimensions start at 0
    num_scales = INT(H5DSget_num_scales(did, INT(idx, C_INT) - 1_C_INT))

    errcode = 0
    IF(num_scales .LT. 0) errcode = -1

  END SUBROUTINE H5DSget_num_scales_f

END MODULE h5ds






