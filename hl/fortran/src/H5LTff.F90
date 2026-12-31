!> @defgroup FH5LT Fortran High Level Lite (H5LT) Interface
!!
!! @see H5LT, C-HL API
!!
!! @see @ref H5LT_UG, User Guide
!!

!> @ingroup H5LT
!!
!! @brief This module contains Fortran interfaces for H5LT.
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

#include <H5config_f.inc>

#ifdef H5_DOXYGEN
MODULE H5LT
#else
MODULE H5LT_CONST
#endif

  USE, INTRINSIC :: ISO_C_BINDING
  USE h5fortran_types
  USE hdf5

#ifndef H5_DOXYGEN

  INTERFACE h5ltmake_dataset_f
     MODULE PROCEDURE h5ltmake_dataset_f_ptr
  END INTERFACE

  INTERFACE h5ltread_dataset_f
     MODULE PROCEDURE h5ltread_dataset_f_ptr
  END INTERFACE

#endif

CONTAINS

#ifndef H5_DOXYGEN
  ! Helpers shared by the specific make/read/attribute routines here and in the generated module

  INTEGER FUNCTION h5ltmake_dataset_impl(loc_id, dset_name, rank, dims, type_id, buf) RESULT(errcode)
    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER,          INTENT(in) :: rank
    INTEGER(hsize_t), DIMENSION(*), INTENT(in) :: dims
    INTEGER(hid_t),   INTENT(in) :: type_id
    TYPE(C_PTR),      INTENT(in) :: buf

    INTEGER(HSIZE_T), DIMENSION(1:MAX(rank,1)) :: c_dims

    INTERFACE
       INTEGER(C_INT) FUNCTION H5LTmake_dataset(loc_id, dset_name, rank, dims, type_id, buf) &
            BIND(C, NAME='H5LTmake_dataset')
         IMPORT :: C_CHAR, C_INT, C_PTR
         IMPORT :: HID_T, HSIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: dset_name
         INTEGER(C_INT), VALUE :: rank
         INTEGER(HSIZE_T), DIMENSION(*) :: dims
         INTEGER(HID_T), VALUE :: type_id
         TYPE(C_PTR), VALUE :: buf
       END FUNCTION H5LTmake_dataset
    END INTERFACE

    ! C orders the dimensions the opposite way
    c_dims(1:rank) = dims(rank:1:-1)

    errcode = INT(H5LTmake_dataset(loc_id, TRIM(dset_name)//C_NULL_CHAR, INT(rank, C_INT), c_dims, type_id, buf))

  END FUNCTION h5ltmake_dataset_impl

  INTEGER FUNCTION h5ltread_dataset_impl(loc_id, dset_name, type_id, buf) RESULT(errcode)
    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER(hid_t),   INTENT(in) :: type_id
    TYPE(C_PTR),      INTENT(in) :: buf

    INTERFACE
       INTEGER(C_INT) FUNCTION H5LTread_dataset(loc_id, dset_name, type_id, buf) &
            BIND(C, NAME='H5LTread_dataset')
         IMPORT :: C_CHAR, C_INT, C_PTR
         IMPORT :: HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: dset_name
         INTEGER(HID_T), VALUE :: type_id
         TYPE(C_PTR), VALUE :: buf
       END FUNCTION H5LTread_dataset
    END INTERFACE

    errcode = INT(H5LTread_dataset(loc_id, TRIM(dset_name)//C_NULL_CHAR, type_id, buf))

  END FUNCTION h5ltread_dataset_impl

  ! Native datatype for a numeric buffer described by its class ('I' or 'R') and element size in bytes
  INTEGER(HID_T) FUNCTION h5lt_native_type(dtype, SizeOf_buf) RESULT(type_id)
    IMPLICIT NONE
    CHARACTER(LEN=*), INTENT(in) :: dtype
    INTEGER(size_t),  INTENT(in) :: SizeOf_buf

    type_id = -1
    IF(dtype(1:1) .EQ. 'I')THEN
       IF(SizeOf_buf .EQ. STORAGE_SIZE(0_C_INT, SIZE_T)/8_SIZE_T)THEN
          type_id = h5kind_to_type(C_INT, H5_INTEGER_KIND)
       ELSE IF(SizeOf_buf .EQ. STORAGE_SIZE(0_C_LONG, SIZE_T)/8_SIZE_T)THEN
          type_id = h5kind_to_type(C_LONG, H5_INTEGER_KIND)
       ELSE IF(SizeOf_buf .EQ. STORAGE_SIZE(0_C_LONG_LONG, SIZE_T)/8_SIZE_T)THEN
          type_id = h5kind_to_type(C_LONG_LONG, H5_INTEGER_KIND)
       ENDIF
    ELSE IF(dtype(1:1) .EQ. 'R')THEN
       IF(SizeOf_buf .EQ. STORAGE_SIZE(0._C_FLOAT, SIZE_T)/8_SIZE_T)THEN
          type_id = H5T_NATIVE_REAL_C_FLOAT
       ELSE IF(SizeOf_buf .EQ. STORAGE_SIZE(0._C_DOUBLE, SIZE_T)/8_SIZE_T)THEN
          type_id = H5T_NATIVE_REAL_C_DOUBLE
#ifdef H5_FORTRAN_HAVE_C_LONG_DOUBLE
       ELSE IF(SizeOf_buf .EQ. STORAGE_SIZE(0._C_LONG_DOUBLE, SIZE_T)/8_SIZE_T)THEN
          type_id = H5T_NATIVE_REAL_C_LONG_DOUBLE
#endif
       ENDIF
    ENDIF

  END FUNCTION h5lt_native_type

  INTEGER FUNCTION h5ltset_attribute_impl(loc_id, dset_name, attr_name, size, buf, dtype, SizeOf_buf) RESULT(errcode)
    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    CHARACTER(LEN=*), INTENT(in) :: attr_name
    INTEGER(size_t),  INTENT(in) :: size       ! Number of elements, or of characters for a string
    TYPE(C_PTR),      INTENT(in) :: buf
    CHARACTER(LEN=*), INTENT(in) :: dtype      ! I=Integer, R=Real, C=Character
    INTEGER(size_t),  INTENT(in) :: SizeOf_buf ! Size of one element in bytes

    INTEGER(HID_T) :: type_id
    CHARACTER(KIND=C_CHAR), DIMENSION(:), POINTER :: chars
    CHARACTER(KIND=C_CHAR), DIMENSION(:), ALLOCATABLE :: c_string
    INTEGER(SIZE_T) :: slen

    INTERFACE
       INTEGER(C_INT) FUNCTION H5LT_set_attribute_numerical(loc_id, obj_name, attr_name, size, tid, buf) &
            BIND(C, NAME='H5LT_set_attribute_numerical')
         IMPORT :: C_CHAR, C_INT, C_PTR
         IMPORT :: HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: obj_name
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: attr_name
         INTEGER(SIZE_T), VALUE :: size
         INTEGER(HID_T), VALUE :: tid
         TYPE(C_PTR), VALUE :: buf
       END FUNCTION H5LT_set_attribute_numerical
    END INTERFACE
    INTERFACE
       INTEGER(C_INT) FUNCTION H5LTset_attribute_string(loc_id, obj_name, attr_name, attr_data) &
            BIND(C, NAME='H5LTset_attribute_string')
         IMPORT :: C_CHAR, C_INT
         IMPORT :: HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: obj_name
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: attr_name
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: attr_data
       END FUNCTION H5LTset_attribute_string
    END INTERFACE

    errcode = 0

    IF(dtype(1:1) .EQ. 'C')THEN
       ! The attribute holds the string without its trailing blanks
       CALL C_F_POINTER(buf, chars, (/size/))
       slen = size
       DO WHILE(slen .GT. 0)
          IF(chars(slen) .NE. ' ') EXIT
          slen = slen - 1
       ENDDO
       ALLOCATE(c_string(1:slen+1))
       c_string(1:slen) = chars(1:slen)
       c_string(slen+1) = C_NULL_CHAR
       errcode = INT(H5LTset_attribute_string(loc_id, TRIM(dset_name)//C_NULL_CHAR, TRIM(attr_name)//C_NULL_CHAR, c_string))
       DEALLOCATE(c_string)
    ELSE IF(dtype(1:1) .EQ. 'I' .OR. dtype(1:1) .EQ. 'R')THEN
       type_id = h5lt_native_type(dtype, SizeOf_buf)
       IF(type_id .LT. 0)THEN
          errcode = -1
          RETURN
       ENDIF
       errcode = INT(H5LT_set_attribute_numerical(loc_id, TRIM(dset_name)//C_NULL_CHAR, TRIM(attr_name)//C_NULL_CHAR, &
            size, type_id, buf))
    ENDIF

  END FUNCTION h5ltset_attribute_impl

  INTEGER FUNCTION h5ltget_attribute_impl(loc_id, dset_name, attr_name, buf, dtype, SizeOf_buf) RESULT(errcode)
    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    CHARACTER(LEN=*), INTENT(in) :: attr_name
    TYPE(C_PTR),      INTENT(in) :: buf
    CHARACTER(LEN=*), INTENT(in) :: dtype      ! I=Integer, R=Real
    INTEGER(size_t),  INTENT(in) :: SizeOf_buf ! Size of one element in bytes

    INTEGER(HID_T) :: type_id

    INTERFACE
       INTEGER(C_INT) FUNCTION H5LTget_attribute(loc_id, obj_name, attr_name, mem_type_id, buf) &
            BIND(C, NAME='H5LTget_attribute')
         IMPORT :: C_CHAR, C_INT, C_PTR
         IMPORT :: HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: obj_name
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: attr_name
         INTEGER(HID_T), VALUE :: mem_type_id
         TYPE(C_PTR), VALUE :: buf
       END FUNCTION H5LTget_attribute
    END INTERFACE

    errcode = 0

    IF(dtype(1:1) .EQ. 'I' .OR. dtype(1:1) .EQ. 'R')THEN
       type_id = h5lt_native_type(dtype, SizeOf_buf)
       IF(type_id .LT. 0)THEN
          errcode = -1
          RETURN
       ENDIF
       errcode = INT(H5LTget_attribute(loc_id, TRIM(dset_name)//C_NULL_CHAR, TRIM(attr_name)//C_NULL_CHAR, type_id, buf))
    ENDIF

  END FUNCTION h5ltget_attribute_impl
#endif

  !-------------------------------------------------------------------------
  ! Make/Read dataset functions
  !-------------------------------------------------------------------------

#ifdef H5_DOXYGEN
  !>
  !! \ingroup FH5LT
  !!
  !! \brief Creates and writes a dataset of a type \p type_id.
  !!
  !! \attention  \fortran_approved
  !!
  !! \param loc_id    Location identifier. The identifier may be that of a file or group.
  !! \param dset_name The name of the dataset to create.
  !! \param rank      Number of dimensions of dataspace.
  !! \param dims      An array of the size of each dimension.
  !! \param type_id   Identifier of the datatype to use when creating the dataset.
  !! \param buf       Buffer with data to be written to the dataset.
  !! \param errcode   \fortran_error
  !!
  !! See C API: @ref H5LTmake_dataset()
  !!
  SUBROUTINE h5ltmake_dataset_f(&
#else
  SUBROUTINE h5ltmake_dataset_f_ptr( &
#endif
       loc_id,&
       dset_name,&
       rank,&
       dims,&
       type_id,&
       buf,&
       errcode)

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(len=*), INTENT(in) :: dset_name
    INTEGER,          INTENT(in) :: rank
    INTEGER(hsize_t), DIMENSION(*), INTENT(in) :: dims
    INTEGER(hid_t),   INTENT(in) :: type_id
    TYPE(C_PTR) :: buf
    INTEGER :: errcode

    errcode = h5ltmake_dataset_impl(loc_id,dset_name,rank,dims,type_id,buf)

#ifdef H5_DOXYGEN
  END SUBROUTINE h5ltmake_dataset_f
#else
  END SUBROUTINE h5ltmake_dataset_f_ptr
#endif

#ifdef H5_DOXYGEN
  !>
  !! \ingroup FH5LT
  !!
  !! \brief Creates and writes a dataset of a type \p type_id.
  !!
  !! \attention \fortran_obsolete
  !!
  !! \param loc_id    Location identifier. The identifier may be that of a file or group.
  !! \param dset_name The name of the dataset to create.
  !! \param rank      Number of dimensions of dataspace.
  !! \param dims      An array of the size of each dimension. Limited to seven dimensions.
  !! \param type_id   Identifier of the datatype to use when creating the dataset.
  !! \param buf       Buffer with data to be written to the dataset.
  !! \param errcode   \fortran_error
  !!
  !! See C API: @ref H5LTmake_dataset()
  !!
   SUBROUTINE h5ltmake_dataset_f(&
#else
  SUBROUTINE h5ltmake_dataset_f_int1(&
#endif
       loc_id,&
       dset_name,&
       rank,&
       dims,&
       type_id,&
       buf,&
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(len=*), INTENT(in) :: dset_name
    INTEGER,          INTENT(in) :: rank
    INTEGER(hsize_t), DIMENSION(*), INTENT(in) :: dims
    INTEGER(hid_t),   INTENT(in) :: type_id
#ifdef H5_DOXYGEN
    TYPE(TYPE), INTENT(in), DIMENSION(*,*,...) :: buf
#else
    INTEGER, INTENT(in), DIMENSION(*), TARGET :: buf
#endif
    INTEGER :: errcode
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1))
    errcode = h5ltmake_dataset_impl(loc_id,dset_name,rank,dims,type_id,f_ptr)
#ifdef H5_DOXYGEN
  END SUBROUTINE h5ltmake_dataset_f
#else
  END SUBROUTINE h5ltmake_dataset_f_int1

  SUBROUTINE h5ltmake_dataset_f_int2(loc_id,&
       dset_name,&
       rank,&
       dims,&
       type_id,&
       buf,&
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(len=*), INTENT(in) :: dset_name
    INTEGER,          INTENT(in) :: rank
    INTEGER(hsize_t), DIMENSION(*), INTENT(in) :: dims
    INTEGER(hid_t),   INTENT(in) :: type_id
    INTEGER :: errcode
    INTEGER, INTENT(in), &
         DIMENSION(dims(1),dims(2)), TARGET :: buf ! data buffer
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1,1))

    errcode = h5ltmake_dataset_impl(loc_id,dset_name,rank,dims,type_id,f_ptr)

  END SUBROUTINE h5ltmake_dataset_f_int2

  SUBROUTINE h5ltmake_dataset_f_int3(loc_id,&
       dset_name,&
       rank,&
       dims,&
       type_id,&
       buf,&
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER,          INTENT(in) :: rank
    INTEGER(hsize_t), DIMENSION(*), INTENT(in) :: dims
    INTEGER(hid_t),   INTENT(in) :: type_id
    INTEGER :: errcode
    INTEGER, INTENT(in), &
         DIMENSION(dims(1),dims(2),dims(3)), TARGET :: buf ! data buffer
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1,1,1))

    errcode = h5ltmake_dataset_impl(loc_id,dset_name,rank,dims,type_id,f_ptr)

  END SUBROUTINE h5ltmake_dataset_f_int3

  SUBROUTINE h5ltmake_dataset_f_int4(loc_id, dset_name, rank, dims, &
       type_id, buf, errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER,          INTENT(in) :: rank
    INTEGER(hsize_t), DIMENSION(*), INTENT(in) :: dims
    INTEGER(hid_t),   INTENT(in) :: type_id
    INTEGER :: errcode
    INTEGER, INTENT(in), &
         DIMENSION(dims(1),dims(2),dims(3),dims(4)), TARGET :: buf ! data buffer
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1,1,1,1))

    errcode = h5ltmake_dataset_impl(loc_id,dset_name,rank,dims,type_id,f_ptr)

  END SUBROUTINE h5ltmake_dataset_f_int4

  SUBROUTINE h5ltmake_dataset_f_int5(loc_id, dset_name, rank, dims, &
       type_id, buf, errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER,          INTENT(in) :: rank
    INTEGER(hsize_t), DIMENSION(*), INTENT(in) :: dims
    INTEGER(hid_t),   INTENT(in) :: type_id
    INTEGER :: errcode
    INTEGER, INTENT(in), &
         DIMENSION(dims(1),dims(2),dims(3),dims(4),dims(5)), TARGET :: buf ! data buffer
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1,1,1,1,1))

    errcode = h5ltmake_dataset_impl(loc_id,dset_name,rank,dims,type_id,f_ptr)

  END SUBROUTINE h5ltmake_dataset_f_int5

  SUBROUTINE h5ltmake_dataset_f_int6(loc_id, dset_name, rank, dims, &
       type_id, buf, errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER,          INTENT(in) :: rank
    INTEGER(hsize_t), DIMENSION(*), INTENT(in) :: dims
    INTEGER(hid_t),   INTENT(in) :: type_id
    INTEGER :: errcode
    INTEGER, INTENT(in), &
         DIMENSION(dims(1),dims(2),dims(3),dims(4),dims(5),dims(6)), TARGET :: buf ! data buffer
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1,1,1,1,1,1))

    errcode = h5ltmake_dataset_impl(loc_id,dset_name,rank,dims,type_id,f_ptr)

  END SUBROUTINE h5ltmake_dataset_f_int6

  SUBROUTINE h5ltmake_dataset_f_int7(loc_id, dset_name, rank, dims, &
       type_id, buf, errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER,          INTENT(in) :: rank
    INTEGER(hsize_t), DIMENSION(*), INTENT(in) :: dims
    INTEGER(hid_t),   INTENT(in) :: type_id
    INTEGER :: errcode
    INTEGER, INTENT(in), &
         DIMENSION(dims(1),dims(2),dims(3),dims(4),dims(5),dims(6),dims(7)), TARGET :: buf ! data buffer
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1,1,1,1,1,1,1))

    errcode = h5ltmake_dataset_impl(loc_id,dset_name,rank,dims,type_id,f_ptr)

  END SUBROUTINE h5ltmake_dataset_f_int7
#endif

#ifdef H5_DOXYGEN
  !>
  !! \ingroup FH5LT
  !!
  !! \brief Reads a dataset of a type \p type_id.
  !!
  !! \attention \fortran_approved
  !!
  !! \param loc_id    Location identifier. The identifier may be that of a file or group.
  !! \param dset_name The name of the dataset to create.
  !! \param type_id   Identifier of the datatype to use when creating the dataset.
  !! \param buf       Buffer with data to be written to the dataset.
  !! \param errcode   \fortran_error
  !!
  !! See C API: @ref H5LTread_dataset()
  !!
  SUBROUTINE h5ltread_dataset_f(&
#else
  SUBROUTINE h5ltread_dataset_f_ptr(&
#endif
       loc_id,&
       dset_name,&
       type_id,&
       buf,&
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER(hid_t),   INTENT(in) :: type_id
    TYPE(C_PTR) :: buf
    INTEGER :: errcode

    errcode = h5ltread_dataset_impl(loc_id,dset_name,type_id, buf)
#ifdef H5_DOXYGEN
  END SUBROUTINE h5ltread_dataset_f
#else
  END SUBROUTINE h5ltread_dataset_f_ptr
#endif

#ifdef H5_DOXYGEN
  !>
  !! \ingroup FH5LT
  !!
  !! \brief Reads a dataset of a type \p type_id.
  !!
  !! \attention \fortran_obsolete
  !!
  !! \param loc_id    Location identifier. The identifier may be that of a file or group.
  !! \param dset_name The name of the dataset to create.
  !! \param type_id   Identifier of the datatype to use when creating the dataset.
  !! \param buf       Buffer with data to be written to the dataset.
  !! \param dims      An array of the size of each dimension. Limited to seven dimensions.
  !! \param errcode   \fortran_error
  !!
  !! See C API: @ref H5LTread_dataset()
  !!
   SUBROUTINE h5ltread_dataset_f(&
#else
  SUBROUTINE h5ltread_dataset_f_int1(&
#endif
       loc_id,&
       dset_name,&
       type_id,&
       buf,&
       dims,&
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER(hid_t),   INTENT(in) :: type_id
    INTEGER(hsize_t), DIMENSION(*), INTENT(in) :: dims
#ifdef H5_DOXYGEN
    TYPE(TYPE), INTENT(inout), DIMENSION(*,*,...) :: buf
#else
    INTEGER, INTENT(inout), DIMENSION(*), TARGET :: buf
#endif
    INTEGER :: errcode
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1))

    errcode = h5ltread_dataset_impl(loc_id,dset_name,type_id,f_ptr)

#ifdef H5_DOXYGEN
  END SUBROUTINE h5ltread_dataset_f
#else
  END SUBROUTINE h5ltread_dataset_f_int1

  SUBROUTINE h5ltread_dataset_f_int2(loc_id,&
       dset_name,&
       type_id,&
       buf,&
       dims,&
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER(hid_t),   INTENT(in) :: type_id
    INTEGER(hsize_t), DIMENSION(*), INTENT(in) :: dims
    INTEGER :: errcode
    INTEGER, INTENT(inout), &
         DIMENSION(dims(1),dims(2)), TARGET :: buf
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1,1))

    errcode = h5ltread_dataset_impl(loc_id,dset_name,type_id,f_ptr)

  END SUBROUTINE h5ltread_dataset_f_int2

  SUBROUTINE h5ltread_dataset_f_int3(loc_id,&
       dset_name,&
       type_id,&
       buf,&
       dims,&
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER(hid_t),   INTENT(in) :: type_id
    INTEGER(hsize_t), DIMENSION(*), INTENT(in) :: dims
    INTEGER :: errcode
    INTEGER, INTENT(inout), &
         DIMENSION(dims(1),dims(2),dims(3)), TARGET :: buf
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1,1,1))

    errcode = h5ltread_dataset_impl(loc_id,dset_name,type_id,f_ptr)

  END SUBROUTINE h5ltread_dataset_f_int3

  SUBROUTINE h5ltread_dataset_f_int4(loc_id, dset_name, type_id, buf, &
       dims, errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER(hid_t),   INTENT(in) :: type_id
    INTEGER(hsize_t), DIMENSION(*), INTENT(in) :: dims
    INTEGER :: errcode
    INTEGER, INTENT(inout), &
         DIMENSION(dims(1),dims(2),dims(3),dims(4)), TARGET :: buf
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1,1,1,1))

    errcode = h5ltread_dataset_impl(loc_id,dset_name,type_id,f_ptr)

  END SUBROUTINE h5ltread_dataset_f_int4

  SUBROUTINE h5ltread_dataset_f_int5(loc_id, dset_name, type_id, buf, &
       dims, errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER(hid_t),   INTENT(in) :: type_id
    INTEGER(hsize_t), DIMENSION(*), INTENT(in) :: dims
    INTEGER :: errcode
    INTEGER, INTENT(inout), &
         DIMENSION(dims(1),dims(2),dims(3),dims(4),dims(5)), TARGET :: buf
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1,1,1,1,1))

    errcode = h5ltread_dataset_impl(loc_id,dset_name,type_id,f_ptr)

  END SUBROUTINE h5ltread_dataset_f_int5

  SUBROUTINE h5ltread_dataset_f_int6(loc_id, dset_name, type_id, buf, &
       dims, errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER(hid_t),   INTENT(in) :: type_id
    INTEGER(hsize_t), DIMENSION(*), INTENT(in) :: dims
    INTEGER :: errcode
    INTEGER, INTENT(inout), &
         DIMENSION(dims(1),dims(2),dims(3),dims(4),dims(5),dims(6)), TARGET :: buf
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1,1,1,1,1,1))

    errcode = h5ltread_dataset_impl(loc_id,dset_name,type_id,f_ptr)

  END SUBROUTINE h5ltread_dataset_f_int6

  SUBROUTINE h5ltread_dataset_f_int7(loc_id, dset_name, type_id, buf, &
       dims, errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER(hid_t),   INTENT(in) :: type_id
    INTEGER(hsize_t), DIMENSION(*), INTENT(in) :: dims
    INTEGER :: errcode
    INTEGER, INTENT(inout), &
         DIMENSION(dims(1),dims(2),dims(3),dims(4),dims(5),dims(6),dims(7)), TARGET :: buf
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1,1,1,1,1,1,1))

    errcode = h5ltread_dataset_impl(loc_id,dset_name,type_id,f_ptr)

  END SUBROUTINE h5ltread_dataset_f_int7

  !-------------------------------------------------------------------------
  ! Function: h5ltmake_dataset_int_f_1
  !
  !! \brief Creates and writes a dataset of H5T_NATIVE_INT type
  !
  ! Return: Success: 0, Failure: -1
  !
  ! Comments:
  !
  !-------------------------------------------------------------------------

  SUBROUTINE h5ltmake_dataset_int_f_1 (loc_id,&
       dset_name,&
       rank,&
       dims,&
       buf,&
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER,          INTENT(in) :: rank
    INTEGER(hsize_t), DIMENSION(*), INTENT(in) :: dims
    INTEGER, INTENT(in), DIMENSION(*), TARGET :: buf
    INTEGER :: errcode
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1))

    errcode = h5ltmake_dataset_impl(loc_id,dset_name,rank,dims,h5t_native_integer,f_ptr)

  END SUBROUTINE h5ltmake_dataset_int_f_1

  SUBROUTINE h5ltmake_dataset_int_f_2 (loc_id,&
       dset_name,&
       rank,&
       dims,&
       buf,&
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER,          INTENT(in) :: rank
    INTEGER(hsize_t), DIMENSION(*), INTENT(in) :: dims
    INTEGER :: errcode
    INTEGER, INTENT(in), &
         DIMENSION(dims(1),dims(2)), TARGET :: buf
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1,1))

    errcode = h5ltmake_dataset_impl(loc_id,dset_name,rank,dims,H5T_NATIVE_INTEGER,f_ptr)

  END SUBROUTINE h5ltmake_dataset_int_f_2

  SUBROUTINE h5ltmake_dataset_int_f_3 (loc_id,&
       dset_name,&
       rank,&
       dims,&
       buf,&
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER,          INTENT(in) :: rank
    INTEGER(hsize_t), DIMENSION(*), INTENT(in) :: dims
    INTEGER :: errcode
    INTEGER, INTENT(in), &
         DIMENSION(dims(1),dims(2),dims(3)), TARGET :: buf
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1,1,1))

    errcode = h5ltmake_dataset_impl(loc_id,dset_name,rank,dims,H5T_NATIVE_INTEGER,f_ptr)

  END SUBROUTINE h5ltmake_dataset_int_f_3

  SUBROUTINE h5ltmake_dataset_int_f_4(loc_id, dset_name, rank, dims, &
       buf, errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER,          INTENT(in) :: rank
    INTEGER(hsize_t), DIMENSION(*), INTENT(in) :: dims
    INTEGER :: errcode
    INTEGER, INTENT(in), &
         DIMENSION(dims(1),dims(2),dims(3),dims(4)), TARGET :: buf
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1,1,1,1))

    errcode = h5ltmake_dataset_impl(loc_id,dset_name,rank,dims,H5T_NATIVE_INTEGER,f_ptr)

  END SUBROUTINE h5ltmake_dataset_int_f_4

  SUBROUTINE h5ltmake_dataset_int_f_5(loc_id, dset_name, rank, dims, &
       buf, errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER,          INTENT(in) :: rank
    INTEGER(hsize_t), DIMENSION(*), INTENT(in) :: dims
    INTEGER :: errcode
    INTEGER, INTENT(in), &
         DIMENSION(dims(1),dims(2),dims(3),dims(4),dims(5)), TARGET :: buf
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1,1,1,1,1))

    errcode = h5ltmake_dataset_impl(loc_id,dset_name,rank,dims,H5T_NATIVE_INTEGER,f_ptr)

  END SUBROUTINE h5ltmake_dataset_int_f_5

  SUBROUTINE h5ltmake_dataset_int_f_6(loc_id, dset_name, rank, dims, &
       buf, errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER,          INTENT(in) :: rank
    INTEGER(hsize_t), DIMENSION(*), INTENT(in) :: dims
    INTEGER :: errcode
    INTEGER, INTENT(in), &
         DIMENSION(dims(1),dims(2),dims(3),dims(4),dims(5),dims(6)), TARGET :: buf
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1,1,1,1,1,1))

    errcode = h5ltmake_dataset_impl(loc_id,dset_name,rank,dims,H5T_NATIVE_INTEGER,f_ptr)

  END SUBROUTINE h5ltmake_dataset_int_f_6

  SUBROUTINE h5ltmake_dataset_int_f_7(loc_id, dset_name, rank, dims, &
       buf, errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER,          INTENT(in) :: rank
    INTEGER(hsize_t), DIMENSION(*), INTENT(in) :: dims
    INTEGER :: errcode
    INTEGER, INTENT(in), &
         DIMENSION(dims(1),dims(2),dims(3),dims(4),dims(5),dims(6),dims(7)), TARGET :: buf
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1,1,1,1,1,1,1))

    errcode = h5ltmake_dataset_impl(loc_id,dset_name,rank,dims,H5T_NATIVE_INTEGER,f_ptr)

  END SUBROUTINE h5ltmake_dataset_int_f_7

  !-------------------------------------------------------------------------
  ! Function(s): h5ltread_dataset_int_f_(1-7)
  !
  !! \brief Read a dataset
  !
  ! Return: Success: 0, Failure: -1
  !
  ! Comments:
  !
  !-------------------------------------------------------------------------

  SUBROUTINE h5ltread_dataset_int_f_1(loc_id,&
       dset_name,&
       buf,&
       dims,&
       errcode )

    IMPLICIT NONE
    INTEGER(HID_T),   INTENT(IN) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER(hsize_t), DIMENSION(*), INTENT(in) :: dims
    INTEGER :: errcode
    INTEGER, INTENT(inout), &
         DIMENSION(dims(1)), TARGET :: buf
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1))

    errcode = h5ltread_dataset_impl(loc_id,dset_name,H5T_NATIVE_INTEGER,f_ptr)

  END SUBROUTINE h5ltread_dataset_int_f_1

  SUBROUTINE h5ltread_dataset_int_f_2(loc_id,&
       dset_name,&
       buf,&
       dims,&
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER(hsize_t), DIMENSION(*), INTENT(in) :: dims
    INTEGER :: errcode
    INTEGER, INTENT(inout), &
         DIMENSION(dims(1),dims(2)), TARGET :: buf
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1,1))

    errcode = h5ltread_dataset_impl(loc_id,dset_name,H5T_NATIVE_INTEGER,f_ptr)

  END SUBROUTINE h5ltread_dataset_int_f_2

  SUBROUTINE h5ltread_dataset_int_f_3(loc_id,&
       dset_name,&
       buf,&
       dims,&
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER(hsize_t), DIMENSION(*), INTENT(in) :: dims
    INTEGER :: errcode
    INTEGER, INTENT(inout), &
         DIMENSION(dims(1),dims(2),dims(3)), TARGET :: buf
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1,1,1))

    errcode = h5ltread_dataset_impl(loc_id,dset_name,H5T_NATIVE_INTEGER,f_ptr)

  END SUBROUTINE h5ltread_dataset_int_f_3

  SUBROUTINE h5ltread_dataset_int_f_4(loc_id, dset_name, buf, dims, errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER(hsize_t), DIMENSION(*), INTENT(in) :: dims
    INTEGER :: errcode
    INTEGER, INTENT(inout), &
         DIMENSION(dims(1),dims(2),dims(3),dims(4)), TARGET :: buf
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1,1,1,1))

    errcode = h5ltread_dataset_impl(loc_id,dset_name,H5T_NATIVE_INTEGER,f_ptr)

  END SUBROUTINE h5ltread_dataset_int_f_4

  SUBROUTINE h5ltread_dataset_int_f_5(loc_id, dset_name, buf, dims, errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER(hsize_t), DIMENSION(*), INTENT(in) :: dims
    INTEGER :: errcode
    INTEGER, INTENT(inout), &
         DIMENSION(dims(1),dims(2),dims(3),dims(4),dims(5)), TARGET :: buf
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1,1,1,1,1))

    errcode = h5ltread_dataset_impl(loc_id,dset_name,H5T_NATIVE_INTEGER,f_ptr)

  END SUBROUTINE h5ltread_dataset_int_f_5

  SUBROUTINE h5ltread_dataset_int_f_6(loc_id, dset_name, buf, dims, errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER(hsize_t), DIMENSION(*), INTENT(in) :: dims
    INTEGER :: errcode
    INTEGER, INTENT(inout), &
         DIMENSION(dims(1),dims(2),dims(3),dims(4),dims(5),dims(6)), TARGET :: buf
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1,1,1,1,1,1))

    errcode = h5ltread_dataset_impl(loc_id,dset_name,H5T_NATIVE_INTEGER,f_ptr)

  END SUBROUTINE h5ltread_dataset_int_f_6

  SUBROUTINE h5ltread_dataset_int_f_7(loc_id, dset_name, buf, dims, errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER(hsize_t), DIMENSION(*), INTENT(in) :: dims
    INTEGER :: errcode
    INTEGER, INTENT(inout), &
         DIMENSION(dims(1),dims(2),dims(3),dims(4),dims(5),dims(6),dims(7)), TARGET :: buf
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1,1,1,1,1,1,1))

    errcode = h5ltread_dataset_impl(loc_id,dset_name,H5T_NATIVE_INTEGER,f_ptr)

  END SUBROUTINE h5ltread_dataset_int_f_7


  !-------------------------------------------------------------------------
  ! Function: h5ltmake_dataset_string_f
  !
  !! \brief Creates and writes a dataset
  !
  ! Return: Success: 0, Failure: -1
  !
  ! Comments:
  !
  !-------------------------------------------------------------------------

  SUBROUTINE h5ltmake_dataset_string_f(loc_id,&
       dset_name,&
       buf,&
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    CHARACTER(LEN=*), INTENT(in) :: buf
    INTEGER :: errcode

    INTERFACE
       INTEGER(C_INT) FUNCTION H5LTmake_dataset_string(loc_id, dset_name, buf) &
            BIND(C, NAME='H5LTmake_dataset_string')
         IMPORT :: C_CHAR, C_INT
         IMPORT :: HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: dset_name
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: buf
       END FUNCTION H5LTmake_dataset_string
    END INTERFACE

    errcode = INT(H5LTmake_dataset_string(loc_id, TRIM(dset_name)//C_NULL_CHAR, TRIM(buf)//C_NULL_CHAR))

  END SUBROUTINE h5ltmake_dataset_string_f

  !-------------------------------------------------------------------------
  ! Function: h5ltread_dataset_string_f
  !
  !! \brief Read a dataset
  !
  ! Return: Success: 0, Failure: -1
  !
  ! Comments:
  !
  !-------------------------------------------------------------------------

  SUBROUTINE h5ltread_dataset_string_f(loc_id,&
       dset_name,&
       buf,&
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    CHARACTER(LEN=*), INTENT(inout) :: buf
    INTEGER :: errcode

    CHARACTER(KIND=C_CHAR), DIMENSION(:), ALLOCATABLE :: c_buf
    INTEGER(HSIZE_T), DIMENSION(:), ALLOCATABLE :: c_dims
    INTEGER(C_INT) :: c_rank, c_type_class
    INTEGER(SIZE_T) :: type_size, nbytes, i

    INTERFACE
       INTEGER(C_INT) FUNCTION H5LTget_dataset_ndims(loc_id, dset_name, rank) &
            BIND(C, NAME='H5LTget_dataset_ndims')
         IMPORT :: C_CHAR, C_INT
         IMPORT :: HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: dset_name
         INTEGER(C_INT) :: rank
       END FUNCTION H5LTget_dataset_ndims
    END INTERFACE
    INTERFACE
       INTEGER(C_INT) FUNCTION H5LTget_dataset_info(loc_id, dset_name, dims, type_class, type_size) &
            BIND(C, NAME='H5LTget_dataset_info')
         IMPORT :: C_CHAR, C_INT
         IMPORT :: HID_T, HSIZE_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: dset_name
         INTEGER(HSIZE_T), DIMENSION(*) :: dims
         INTEGER(C_INT) :: type_class
         INTEGER(SIZE_T) :: type_size
       END FUNCTION H5LTget_dataset_info
    END INTERFACE
    INTERFACE
       INTEGER(C_INT) FUNCTION H5LTread_dataset_string(loc_id, dset_name, buf) &
            BIND(C, NAME='H5LTread_dataset_string')
         IMPORT :: C_CHAR, C_INT
         IMPORT :: HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: dset_name
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: buf
       END FUNCTION H5LTread_dataset_string
    END INTERFACE

    ! The C API copies everything the dataset stores, so read into a buffer sized
    ! from the dataset and return as much of it as buf holds
    errcode = INT(H5LTget_dataset_ndims(loc_id, TRIM(dset_name)//C_NULL_CHAR, c_rank))
    IF(errcode .LT. 0) RETURN
    ALLOCATE(c_dims(1:MAX(c_rank, 1_C_INT)), STAT=errcode)
    IF(errcode .NE. 0)THEN
       errcode = -1
       RETURN
    ENDIF
    errcode = INT(H5LTget_dataset_info(loc_id, TRIM(dset_name)//C_NULL_CHAR, c_dims, c_type_class, type_size))
    IF(errcode .LT. 0)THEN
       DEALLOCATE(c_dims)
       RETURN
    ENDIF
    nbytes = type_size*INT(PRODUCT(c_dims(1:c_rank)), SIZE_T)
    DEALLOCATE(c_dims)

    ALLOCATE(c_buf(1:nbytes+1), STAT=errcode)
    IF(errcode .NE. 0)THEN
       errcode = -1
       RETURN
    ENDIF

    errcode = INT(H5LTread_dataset_string(loc_id, TRIM(dset_name)//C_NULL_CHAR, c_buf))
    IF(errcode .GE. 0)THEN
       DO i = 1, MIN(nbytes, INT(LEN(buf), SIZE_T))
          buf(i:i) = c_buf(i)
       ENDDO
    ENDIF
    DEALLOCATE(c_buf)

  END SUBROUTINE h5ltread_dataset_string_f

#endif

  !-------------------------------------------------------------------------
  ! Make/Read attribute functions
  !-------------------------------------------------------------------------

  !>
  !! \ingroup FH5LT
  !!
  !! \brief Creates and writes an attribute and is a generic replacement for data type specific
  !!        Fortran h5ltset_attribute_*_f APIs. There is no C equivalent API.
  !!
  !! \attention  \fortran_approved
  !!
  !! \param loc_id          Location identifier. The identifier may be that of a file or group.
  !! \param dset_name       The name of the dataset to create.
  !! \param attr_name       The name of the attribute to create.
  !! \param buf             The data buffer.
  !! \param buf_type        Valid data types are CHARACTER, INTEGER or REAL.
  !!                        NOTE: only the first character matters and is case insensitive.
  !! \param SizeOf_buf_type Size of \p buf&apos;s data type, in bytes.
  !! \param size            Size of attribute array.
  !! \param errcode         \fortran_error
  !!
  SUBROUTINE h5ltset_attribute_f(loc_id,&
       dset_name,&
       attr_name,&
       buf,&
       buf_type,&
       SizeOf_buf_type, &
       size,&
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    CHARACTER(LEN=*), INTENT(in) :: attr_name
    TYPE(C_PTR) :: buf
    CHARACTER(LEN=*), INTENT(in) :: buf_type
    INTEGER(size_t),  INTENT(in) :: size
    INTEGER(size_t),  INTENT(in) :: SizeOf_buf_type
    INTEGER, INTENT(out) :: errcode

    CHARACTER(KIND=C_CHAR) :: buf_type_uppercase


    buf_type_uppercase(1:1) = buf_type(1:1)
    IF(buf_type_uppercase(1:1).EQ.'i')THEN
       buf_type_uppercase(1:1) = 'I'
    ELSE IF(buf_type_uppercase(1:1).EQ.'r')THEN
       buf_type_uppercase(1:1) = 'R'
    ELSE IF(buf_type_uppercase(1:1).EQ.'c')THEN
       buf_type_uppercase(1:1) = 'C'
    ENDIF

    errcode = h5ltset_attribute_impl(loc_id,dset_name,attr_name,size,&
         buf,buf_type_uppercase(1:1)//C_NULL_CHAR, SizeOf_buf_type)

  END SUBROUTINE h5ltset_attribute_f

  !>
  !! \ingroup FH5LT
  !!
  !! \brief Creates and writes an attribute.
  !!
  !! \attention  \fortran_obsolete
  !!
  !! \param loc_id    Identifier of the object (dataset or group) to create the attribute within
  !! \param obj_name  The name of the object to attach the attribute.
  !! \param attr_name The attribute name.
  !! \param buf       Buffer with data to be written to the attribute.
  !! \param size      The size of the 1D array (one in the case of a scalar attribute).
  !!                  This value is used by H5Screate_simple() to create the dataspace.
  !! \param errcode   \fortran_error
  !!
  !! See C API: @ref H5LTset_attribute_int()
  !!
  SUBROUTINE h5ltset_attribute_int_f(loc_id,&
       obj_name,&
       attr_name,&
       buf,&
       size,&
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: obj_name
    CHARACTER(LEN=*), INTENT(in) :: attr_name
    INTEGER(size_t),  INTENT(in) :: size
    INTEGER :: errcode
    INTEGER, DIMENSION(*), TARGET :: buf
    TYPE(C_PTR) :: f_ptr
    INTEGER(size_t) :: SizeOf_buf_type

    f_ptr = C_LOC(buf(1:1))

#ifdef H5_FORTRAN_HAVE_STORAGE_SIZE
    SizeOf_buf_type = STORAGE_SIZE(buf(1), c_size_t)/STORAGE_SIZE(c_char_'a',c_size_t)
#else
    SizeOf_buf_type = SIZEOF(buf(1))
#endif

    errcode = h5ltset_attribute_impl(loc_id,obj_name,attr_name,size,&
         f_ptr,'I'//C_NULL_CHAR,SizeOf_buf_type)

  END SUBROUTINE h5ltset_attribute_int_f

  !>
  !! \ingroup FH5LT
  !!
  !! \brief Creates and writes an attribute.
  !!
  !! \attention  \fortran_obsolete
  !!
  !! \param loc_id    Identifier of the object (dataset or group) to create the attribute within
  !! \param obj_name  The name of the object to attach the attribute.
  !! \param attr_name The attribute name.
  !! \param buf       Buffer with data to be written to the attribute.
  !! \param size      The size of the 1D array (one in the case of a scalar attribute).
  !!                  This value is used by H5Screate_simple() to create the dataspace.
  !! \param errcode   \fortran_error
  !!
  !! See C API: @ref H5LTset_attribute_float()
  !!
  SUBROUTINE h5ltset_attribute_float_f(loc_id,&
       obj_name,&
       attr_name,&
       buf,&
       size,&
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: obj_name
    CHARACTER(LEN=*), INTENT(in) :: attr_name
    INTEGER(size_t),  INTENT(in) :: size
    INTEGER :: errcode
    REAL(KIND=C_FLOAT), INTENT(in), DIMENSION(*), TARGET :: buf
    TYPE(C_PTR) :: f_ptr
    INTEGER(size_t) :: SizeOf_buf_type

    f_ptr = C_LOC(buf(1))
#ifdef H5_FORTRAN_HAVE_STORAGE_SIZE
    SizeOf_buf_type = STORAGE_SIZE(buf(1), c_size_t)/STORAGE_SIZE(c_char_'a',c_size_t)
#else
    SizeOf_buf_type = SIZEOF(buf(1))
#endif

    errcode = h5ltset_attribute_impl(loc_id,obj_name,attr_name,size,&
         f_ptr,'R'//C_NULL_CHAR, SizeOf_buf_type)

  END SUBROUTINE h5ltset_attribute_float_f

  !>
  !! \ingroup FH5LT
  !!
  !! \brief Creates and writes an attribute.
  !!
  !! \attention  \fortran_obsolete
  !!
  !! \param loc_id    Identifier of the object (dataset or group) to create the attribute within
  !! \param obj_name  The name of the object to attach the attribute.
  !! \param attr_name The attribute name.
  !! \param buf       Buffer with data to be written to the attribute.
  !! \param size      The size of the 1D array (one in the case of a scalar attribute).
  !!                  This value is used by H5Screate_simple() to create the dataspace.
  !! \param errcode   \fortran_error
  !!
  !! See C API: @ref H5LTset_attribute_double()
  !!
  SUBROUTINE h5ltset_attribute_double_f(loc_id,&
       obj_name,&
       attr_name,&
       buf,&
       size,&
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: obj_name
    CHARACTER(LEN=*), INTENT(in) :: attr_name
    INTEGER(size_t),  INTENT(in) :: size
    INTEGER :: errcode
    REAL(KIND=C_DOUBLE), INTENT(in), DIMENSION(*), TARGET :: buf
    TYPE(C_PTR) :: f_ptr
    INTEGER(size_t) :: SizeOf_buf_type

    f_ptr = C_LOC(buf(1))

#ifdef H5_FORTRAN_HAVE_STORAGE_SIZE
    SizeOf_buf_type = STORAGE_SIZE(buf(1), c_size_t)/STORAGE_SIZE(c_char_'a',c_size_t)
#else
    SizeOf_buf_type = SIZEOF(buf(1))
#endif

    errcode = h5ltset_attribute_impl(loc_id,obj_name,attr_name,size,&
         f_ptr,'R'//C_NULL_CHAR,SizeOf_buf_type)

  END SUBROUTINE h5ltset_attribute_double_f

  !>
  !! \ingroup FH5LT
  !!
  !! \brief Creates and writes an attribute.
  !!
  !! \attention  \fortran_obsolete
  !!
  !! \param loc_id    Identifier of the object (dataset or group) to create the attribute within
  !! \param obj_name  The name of the object to attach the attribute.
  !! \param attr_name The attribute name.
  !! \param buf       Buffer with data to be written to the attribute.
  !! \param errcode   \fortran_error
  !!
  !! See C API: @ref H5LTset_attribute_string()
  !!
  SUBROUTINE h5ltset_attribute_string_f(loc_id,&
       obj_name,&
       attr_name,&
       buf,&
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: obj_name
    CHARACTER(LEN=*), INTENT(in) :: attr_name
    INTEGER :: errcode
    CHARACTER(LEN=*), DIMENSION(*), INTENT(in), TARGET :: buf
    TYPE(C_PTR) :: f_ptr
    INTEGER(size_t) :: SizeOf_buf_type

    f_ptr = C_LOC(buf(1)(1:1))

#ifdef H5_FORTRAN_HAVE_STORAGE_SIZE
    SizeOf_buf_type = STORAGE_SIZE(buf(1)(1:1), c_size_t)/STORAGE_SIZE(c_char_'a',c_size_t)
#else
    SizeOf_buf_type = SIZEOF(buf(1:1)(1:1))
#endif

    errcode = h5ltset_attribute_impl(loc_id,obj_name,attr_name,INT(LEN(buf), SIZE_T),&
         f_ptr,'C'//C_NULL_CHAR, SizeOf_buf_type)

  END SUBROUTINE h5ltset_attribute_string_f
  !>
  !! \ingroup FH5LT
  !!
  !! \brief Reads an attribute from disk.
  !!
  !! \attention  \fortran_approved
  !!
  !! \param loc_id          Location identifier. The identifier may be that of a file or group.
  !! \param obj_name        The name of the object that the attribute is attached to.
  !! \param attr_name       The name of the attribute to create.
  !! \param buf             The data buffer.
  !! \param buf_type        Valid data types are CHARACTER, INTEGER or REAL.
  !!                        NOTE: only the first character matters and is case insensitive.
  !! \param SizeOf_buf_type Size of \p buf&apos;s data type, in bytes.
  !! \param errcode         \fortran_error
  !!
  !! See C API: @ref H5LTget_attribute()
  !!
  SUBROUTINE h5ltget_attribute_f(loc_id,&
       obj_name,&
       attr_name,&
       buf, buf_type, SizeOf_buf_type, &
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: obj_name
    CHARACTER(LEN=*), INTENT(in) :: attr_name
    TYPE(C_PTR) :: buf
    CHARACTER(LEN=*), INTENT(in) :: buf_type
    INTEGER(size_t), INTENT(in) :: SizeOf_buf_type
    INTEGER, INTENT(out) :: errcode
    CHARACTER(KIND=C_CHAR) :: buf_type_uppercase


    buf_type_uppercase(1:1) = buf_type(1:1)
    IF(buf_type_uppercase(1:1).EQ.'i')THEN
       buf_type_uppercase(1:1) = 'I'
    ELSE IF(buf_type_uppercase(1:1).EQ.'r')THEN
       buf_type_uppercase(1:1) = 'R'
    ELSE IF(buf_type_uppercase(1:1).EQ.'c')THEN
       buf_type_uppercase(1:1) = 'C'
    ENDIF
    errcode = h5ltget_attribute_impl(loc_id,obj_name,attr_name, &
         buf, buf_type_uppercase//C_NULL_CHAR, SizeOf_buf_type)

  END SUBROUTINE h5ltget_attribute_f

  !>
  !! \ingroup FH5LT
  !!
  !! \brief Reads an attribute from disk.
  !!
  !! \attention  \fortran_obsolete
  !!
  !! \param loc_id    Identifier of the object (dataset or group) to create the attribute within
  !! \param obj_name  The name of the object that the attribute is attached to.
  !! \param attr_name The attribute name.
  !! \param buf       Buffer with data to be written to the attribute.
  !! \param errcode   \fortran_error
  !!
  !! See C API: @ref H5LTget_attribute_int()
  !!
  SUBROUTINE h5ltget_attribute_int_f(loc_id,&
       obj_name,&
       attr_name,&
       buf,&
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: obj_name
    CHARACTER(LEN=*), INTENT(in) :: attr_name
    INTEGER :: errcode
    INTEGER, INTENT(inout), DIMENSION(*), TARGET :: buf
    TYPE(C_PTR) :: f_ptr
    INTEGER(size_t) :: SizeOf_buf

    f_ptr = C_LOC(buf(1))

#ifdef H5_FORTRAN_HAVE_STORAGE_SIZE
    SizeOf_buf = STORAGE_SIZE(buf(1), c_size_t)/STORAGE_SIZE(c_char_'a',c_size_t)
#else
    SizeOf_buf = SIZEOF(buf(1))
#endif
    errcode = h5ltget_attribute_impl(loc_id,obj_name,attr_name,f_ptr,'I'//C_NULL_CHAR, SizeOf_buf)

  END SUBROUTINE h5ltget_attribute_int_f

  !>
  !! \ingroup FH5LT
  !!
  !! \brief Reads an attribute from disk.
  !!
  !! \attention  \fortran_obsolete
  !!
  !! \param loc_id    Identifier of the object (dataset or group) to create the attribute within
  !! \param obj_name  The name of the object that the attribute is attached to.
  !! \param attr_name The attribute name.
  !! \param buf       Buffer with data to be written to the attribute.
  !! \param errcode   \fortran_error
  !!
  !! See C API: @ref H5LTget_attribute_float()
  !!
  SUBROUTINE h5ltget_attribute_float_f(loc_id,&
       obj_name,&
       attr_name,&
       buf,&
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: obj_name
    CHARACTER(LEN=*), INTENT(in) :: attr_name
    INTEGER :: errcode
    REAL(KIND=C_FLOAT), INTENT(inout), DIMENSION(*), TARGET :: buf
    TYPE(C_PTR) :: f_ptr
    INTEGER(size_t) :: SizeOf_buf

    f_ptr = C_LOC(buf(1))
#ifdef H5_FORTRAN_HAVE_STORAGE_SIZE
    SizeOf_buf = STORAGE_SIZE(buf(1), c_size_t)/STORAGE_SIZE(c_char_'a',c_size_t)
#else
    SizeOf_buf = SIZEOF(buf(1))
#endif
    errcode = h5ltget_attribute_impl(loc_id,obj_name,attr_name,f_ptr,'R'//C_NULL_CHAR, SizeOf_buf)

  END SUBROUTINE h5ltget_attribute_float_f

  !>
  !! \ingroup FH5LT
  !!
  !! \brief Reads an attribute from disk.
  !!
  !! \attention  \fortran_obsolete
  !!
  !! \param loc_id    Identifier of the object (dataset or group) to create the attribute within
  !! \param obj_name  The name of the object that the attribute is attached to.
  !! \param attr_name The attribute name.
  !! \param buf       Buffer with data to be written to the attribute.
  !! \param errcode   \fortran_error
  !!
  !! See C API: @ref H5LTget_attribute_double()
  !!
  SUBROUTINE h5ltget_attribute_double_f(loc_id,&
       obj_name,&
       attr_name,&
       buf,&
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: obj_name
    CHARACTER(LEN=*), INTENT(in) :: attr_name
    INTEGER :: errcode
    REAL(KIND=C_DOUBLE),INTENT(inout),DIMENSION(*), TARGET :: buf
    TYPE(C_PTR) :: f_ptr
    INTEGER(size_t) :: SizeOf_buf

    f_ptr = C_LOC(buf(1))
#ifdef H5_FORTRAN_HAVE_STORAGE_SIZE
    SizeOf_buf = STORAGE_SIZE(buf(1), c_size_t)/STORAGE_SIZE(c_char_'a',c_size_t)
#else
    SizeOf_buf = SIZEOF(buf(1))
#endif

    errcode = h5ltget_attribute_impl(loc_id,obj_name,attr_name,f_ptr,'R'//C_NULL_CHAR, SizeOf_buf)

  END SUBROUTINE h5ltget_attribute_double_f

  !>
  !! \ingroup FH5LT
  !!
  !! \brief Reads an attribute from disk.
  !!
  !! \attention  \fortran_obsolete
  !!
  !! \param loc_id    Identifier of the object (dataset or group) to create the attribute within
  !! \param obj_name  The name of the object that the attribute is attached to.
  !! \param attr_name The attribute name.
  !! \param buf       Buffer with data to be written to the attribute.
  !! \param errcode   \fortran_error
  !!
  !! See C API: @ref H5LTget_attribute_string()
  !!
  SUBROUTINE h5ltget_attribute_string_f(loc_id,&
       obj_name,&
       attr_name,&
       buf,&
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: obj_name
    CHARACTER(LEN=*), INTENT(in) :: attr_name
    INTEGER :: errcode
    CHARACTER(LEN=*), INTENT(inout) :: buf

    CHARACTER(KIND=C_CHAR), DIMENSION(:), ALLOCATABLE :: c_buf
    INTEGER(HSIZE_T), DIMENSION(:), ALLOCATABLE :: c_dims
    INTEGER(C_INT) :: c_rank, c_type_class
    INTEGER(SIZE_T) :: type_size, nbytes
    INTEGER :: i

    INTERFACE
       INTEGER(C_INT) FUNCTION H5LTget_attribute_ndims(loc_id, obj_name, attr_name, rank) &
            BIND(C, NAME='H5LTget_attribute_ndims')
         IMPORT :: C_CHAR, C_INT
         IMPORT :: HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: obj_name
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: attr_name
         INTEGER(C_INT) :: rank
       END FUNCTION H5LTget_attribute_ndims
    END INTERFACE
    INTERFACE
       INTEGER(C_INT) FUNCTION H5LTget_attribute_info(loc_id, obj_name, attr_name, dims, type_class, type_size) &
            BIND(C, NAME='H5LTget_attribute_info')
         IMPORT :: C_CHAR, C_INT
         IMPORT :: HID_T, HSIZE_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: obj_name
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: attr_name
         INTEGER(HSIZE_T), DIMENSION(*) :: dims
         INTEGER(C_INT) :: type_class
         INTEGER(SIZE_T) :: type_size
       END FUNCTION H5LTget_attribute_info
    END INTERFACE
    INTERFACE
       INTEGER(C_INT) FUNCTION H5LTget_attribute_string(loc_id, obj_name, attr_name, data) &
            BIND(C, NAME='H5LTget_attribute_string')
         IMPORT :: C_CHAR, C_INT
         IMPORT :: HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: obj_name
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: attr_name
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: data
       END FUNCTION H5LTget_attribute_string
    END INTERFACE

    ! The C API copies the whole stored string, so size the buffer from the attribute
    errcode = INT(H5LTget_attribute_ndims(loc_id, TRIM(obj_name)//C_NULL_CHAR, TRIM(attr_name)//C_NULL_CHAR, c_rank))
    IF(errcode .LT. 0) RETURN
    ALLOCATE(c_dims(1:MAX(c_rank, 1_C_INT)), STAT=errcode)
    IF(errcode .NE. 0)THEN
       errcode = -1
       RETURN
    ENDIF
    errcode = INT(H5LTget_attribute_info(loc_id, TRIM(obj_name)//C_NULL_CHAR, TRIM(attr_name)//C_NULL_CHAR, &
         c_dims, c_type_class, type_size))
    IF(errcode .LT. 0)THEN
       DEALLOCATE(c_dims)
       RETURN
    ENDIF
    nbytes = type_size*INT(PRODUCT(c_dims(1:c_rank)), SIZE_T)
    DEALLOCATE(c_dims)

    ALLOCATE(c_buf(1:MAX(nbytes, INT(LEN(buf), SIZE_T)) + 1), STAT=errcode)
    IF(errcode .NE. 0)THEN
       errcode = -1
       RETURN
    ENDIF
    c_buf(:) = C_NULL_CHAR

    errcode = INT(H5LTget_attribute_string(loc_id, TRIM(obj_name)//C_NULL_CHAR, TRIM(attr_name)//C_NULL_CHAR, c_buf))
    IF(errcode .GE. 0)THEN
       buf = ' '
       DO i = 1, LEN(buf)
          IF(c_buf(i) .EQ. C_NULL_CHAR) EXIT
          buf(i:i) = c_buf(i)
       ENDDO
    ENDIF
    DEALLOCATE(c_buf)

  END SUBROUTINE h5ltget_attribute_string_f

  !-------------------------------------------------------------------------
  ! Query dataset functions
  !-------------------------------------------------------------------------

  !>
  !! \ingroup FH5LT
  !!
  !! \brief Gets the dimensionality of a dataset.
  !!
  !! \param loc_id    Identifier of the object to locate the dataset within.
  !! \param dset_name The dataset name.
  !! \param rank      The dimensionality of the dataset.
  !! \param errcode   \fortran_error
  !!
  !! See C API: @ref H5LTget_dataset_ndims()
  !!
  SUBROUTINE h5ltget_dataset_ndims_f(loc_id,&
       dset_name,&
       rank,&
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER,          INTENT(inout) :: rank
    INTEGER :: errcode

    INTEGER(C_INT) :: c_rank

    INTERFACE
       INTEGER(C_INT) FUNCTION H5LTget_dataset_ndims(loc_id, dset_name, rank) &
            BIND(C, NAME='H5LTget_dataset_ndims')
         IMPORT :: C_CHAR, C_INT
         IMPORT :: HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: dset_name
         INTEGER(C_INT) :: rank
       END FUNCTION H5LTget_dataset_ndims
    END INTERFACE

    errcode = INT(H5LTget_dataset_ndims(loc_id, TRIM(dset_name)//C_NULL_CHAR, c_rank))
    IF(errcode .LT. 0) RETURN

    rank = INT(c_rank)

  END SUBROUTINE h5ltget_dataset_ndims_f

  !>
  !! \ingroup FH5LT
  !!
  !! \brief Determines whether a dataset exists.
  !!
  !! \param loc_id    Identifier of the group containing the dataset.
  !! \param dset_name The dataset name.
  !!
  !! \result Returns zero (false), a positive (true) or a negative (failure) value.
  !!
  !! See C API: @ref H5LTfind_dataset()
  !!
  INTEGER FUNCTION h5ltfind_dataset_f(loc_id, dset_name)

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name

    INTERFACE
       INTEGER(C_INT) FUNCTION H5LTfind_dataset(loc_id, dset_name) &
            BIND(C, NAME='H5LTfind_dataset')
         IMPORT :: C_CHAR, C_INT
         IMPORT :: HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: dset_name
       END FUNCTION H5LTfind_dataset
    END INTERFACE

    h5ltfind_dataset_f = INT(H5LTfind_dataset(loc_id, TRIM(dset_name)//C_NULL_CHAR))

  END FUNCTION h5ltfind_dataset_f

  !>
  !! \ingroup FH5LT
  !!
  !! \brief Retrieves information about a dataset.
  !!
  !! \param loc_id     Identifier of the object to locate the dataset within.
  !! \param dset_name  The dataset name.
  !! \param dims       The dimensions of the dataset.
  !! \param type_class The class identifier. See H5Tget_class_f() for a list of class types.
  !! \param type_size  The size of the datatype in bytes.
  !! \param errcode    \fortran_error
  !!
  !! See C API: @ref H5LTget_dataset_info()
  !!
  SUBROUTINE h5ltget_dataset_info_f(loc_id,&
       dset_name,&
       dims,&
       type_class,&
       type_size,&
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER(hsize_t),DIMENSION(*),INTENT(inout):: dims
    INTEGER, INTENT(inout)         :: type_class
    INTEGER(size_t), INTENT(inout) :: type_size
    INTEGER :: errcode

    INTEGER(HSIZE_T), DIMENSION(:), ALLOCATABLE :: c_dims
    INTEGER(C_INT) :: c_rank, c_type_class

    INTERFACE
       INTEGER(C_INT) FUNCTION H5LTget_dataset_ndims(loc_id, dset_name, rank) &
            BIND(C, NAME='H5LTget_dataset_ndims')
         IMPORT :: C_CHAR, C_INT
         IMPORT :: HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: dset_name
         INTEGER(C_INT) :: rank
       END FUNCTION H5LTget_dataset_ndims
    END INTERFACE
    INTERFACE
       INTEGER(C_INT) FUNCTION H5LTget_dataset_info(loc_id, dset_name, dims, type_class, type_size) &
            BIND(C, NAME='H5LTget_dataset_info')
         IMPORT :: C_CHAR, C_INT
         IMPORT :: HID_T, HSIZE_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: dset_name
         INTEGER(HSIZE_T), DIMENSION(*) :: dims
         INTEGER(C_INT) :: type_class
         INTEGER(SIZE_T) :: type_size
       END FUNCTION H5LTget_dataset_info
    END INTERFACE

    errcode = INT(H5LTget_dataset_ndims(loc_id, TRIM(dset_name)//C_NULL_CHAR, c_rank))
    IF(errcode .LT. 0) RETURN
    ALLOCATE(c_dims(1:MAX(c_rank, 1_C_INT)))

    errcode = INT(H5LTget_dataset_info(loc_id, TRIM(dset_name)//C_NULL_CHAR, c_dims, c_type_class, type_size))
    IF(errcode .GE. 0)THEN
       type_class = INT(c_type_class)
       ! C orders the dimensions the opposite way
       dims(1:c_rank) = c_dims(c_rank:1:-1)
    ENDIF
    DEALLOCATE(c_dims)

  END SUBROUTINE h5ltget_dataset_info_f


  !-------------------------------------------------------------------------
  ! Query attribute functions
  !-------------------------------------------------------------------------

  !>
  !! \ingroup FH5LT
  !!
  !! \brief Gets the dimensionality of an attribute.
  !!
  !! \param loc_id     Identifier of the object (dataset or group) to read the attribute from.
  !! \param obj_name   The name of the object that the attribute is attached to.
  !! \param attr_name  The attribute name.
  !! \param rank       The dimensionality of the attribute.
  !! \param errcode    \fortran_error
  !!
  !! See C API: @ref H5LTget_attribute_ndims()
  !!
  SUBROUTINE h5ltget_attribute_ndims_f(loc_id,&
       obj_name,&
       attr_name,&
       rank,&
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: obj_name
    CHARACTER(LEN=*), INTENT(in) :: attr_name
    INTEGER,          INTENT(inout) :: rank
    INTEGER :: errcode

    INTEGER(C_INT) :: c_rank

    INTERFACE
       INTEGER(C_INT) FUNCTION H5LTget_attribute_ndims(loc_id, obj_name, attr_name, rank) &
            BIND(C, NAME='H5LTget_attribute_ndims')
         IMPORT :: C_CHAR, C_INT
         IMPORT :: HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: obj_name
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: attr_name
         INTEGER(C_INT) :: rank
       END FUNCTION H5LTget_attribute_ndims
    END INTERFACE

    errcode = INT(H5LTget_attribute_ndims(loc_id, TRIM(obj_name)//C_NULL_CHAR, TRIM(attr_name)//C_NULL_CHAR, c_rank))
    IF(errcode .LT. 0) RETURN

    rank = INT(c_rank)

  END SUBROUTINE h5ltget_attribute_ndims_f

  !>
  !! \ingroup FH5LT
  !!
  !! \brief Gets information about an attribute.
  !!
  !! \param loc_id     Identifier of the object (dataset or group) to read the attribute from.
  !! \param obj_name   The name of the object that the attribute is attached to.
  !! \param attr_name  The attribute name.
  !! \param dims       The dimensions of the attribute.
  !! \param type_class The class identifier. For a list of valid class types see: H5Tget_class_f().
  !! \param type_size  The size of the datatype in bytes.
  !! \param errcode    \fortran_error
  !!
  !! See C API: @ref H5LTget_attribute_info()
  !!
  SUBROUTINE h5ltget_attribute_info_f(loc_id,&
       obj_name,&
       attr_name,&
       dims,&
       type_class,&
       type_size,&
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: obj_name
    CHARACTER(LEN=*), INTENT(in) :: attr_name
    INTEGER(hsize_t),DIMENSION(*),INTENT(inout):: dims
    INTEGER, INTENT(inout)         :: type_class
    INTEGER(size_t), INTENT(inout) :: type_size
    INTEGER :: errcode

    INTEGER(HSIZE_T), DIMENSION(:), ALLOCATABLE :: c_dims
    INTEGER(C_INT) :: c_rank, c_type_class

    INTERFACE
       INTEGER(C_INT) FUNCTION H5LTget_attribute_ndims(loc_id, obj_name, attr_name, rank) &
            BIND(C, NAME='H5LTget_attribute_ndims')
         IMPORT :: C_CHAR, C_INT
         IMPORT :: HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: obj_name
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: attr_name
         INTEGER(C_INT) :: rank
       END FUNCTION H5LTget_attribute_ndims
    END INTERFACE
    INTERFACE
       INTEGER(C_INT) FUNCTION H5LTget_attribute_info(loc_id, obj_name, attr_name, dims, type_class, type_size) &
            BIND(C, NAME='H5LTget_attribute_info')
         IMPORT :: C_CHAR, C_INT
         IMPORT :: HID_T, HSIZE_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: obj_name
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: attr_name
         INTEGER(HSIZE_T), DIMENSION(*) :: dims
         INTEGER(C_INT) :: type_class
         INTEGER(SIZE_T) :: type_size
       END FUNCTION H5LTget_attribute_info
    END INTERFACE

    errcode = INT(H5LTget_attribute_ndims(loc_id, TRIM(obj_name)//C_NULL_CHAR, TRIM(attr_name)//C_NULL_CHAR, c_rank))
    IF(errcode .LT. 0) RETURN
    ALLOCATE(c_dims(1:MAX(c_rank, 1_C_INT)))

    errcode = INT(H5LTget_attribute_info(loc_id, TRIM(obj_name)//C_NULL_CHAR, TRIM(attr_name)//C_NULL_CHAR, &
         c_dims, c_type_class, type_size))
    IF(errcode .GE. 0)THEN
       type_class = INT(c_type_class)
       ! C orders the dimensions the opposite way
       dims(1:c_rank) = c_dims(c_rank:1:-1)
    ENDIF
    DEALLOCATE(c_dims)

  END SUBROUTINE h5ltget_attribute_info_f

  !>
  !! \ingroup FH5LT
  !!
  !! \brief Determines whether an HDF5 path is valid and, optionally, whether the path resolves to an HDF5 object.
  !!
  !! \param loc_id              Identifier of an object in the file.
  !! \param path                The path to the object to check; links in path may be of any type.
  !! \param check_object_valid	Indicates whether to check if the final component of the path resolves to a valid object.
  !! \param path_valid          Object status.
  !! \param errcode             \fortran_error
  !!
  !! See C API: @ref H5LTpath_valid()
  !!
  SUBROUTINE h5ltpath_valid_f(loc_id, path, check_object_valid, path_valid, errcode)

    IMPLICIT NONE
    INTEGER(hid_t)  , INTENT(IN)  :: loc_id
    CHARACTER(LEN=*), INTENT(IN)  :: path
    LOGICAL         , INTENT(IN)  :: check_object_valid
    LOGICAL         , INTENT(OUT) :: path_valid
    INTEGER         , INTENT(OUT) :: errcode


    INTEGER(C_INT) :: status
    LOGICAL(C_BOOL) :: c_check

    INTERFACE
       INTEGER(C_INT) FUNCTION H5LTpath_valid(loc_id, path, check_object_valid) &
            BIND(C, NAME='H5LTpath_valid')
         IMPORT :: C_BOOL, C_CHAR, C_INT
         IMPORT :: HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: path
         LOGICAL(C_BOOL), VALUE :: check_object_valid
       END FUNCTION H5LTpath_valid
    END INTERFACE

    ! C requires a true bool to be exactly one, which .TRUE. need not be
    c_check = TRANSFER(0_C_INT8_T, c_check)
    IF(check_object_valid) c_check = TRANSFER(1_C_INT8_T, c_check)

    status = H5LTpath_valid(loc_id, TRIM(path)//C_NULL_CHAR, c_check)

    path_valid = status .GT. 0_C_INT
    errcode = 0
    IF(status .LT. 0_C_INT) errcode = -1

  END SUBROUTINE h5ltpath_valid_f

#ifdef H5_DOXYGEN
END MODULE H5LT
#else
END MODULE H5LT_CONST
#endif






