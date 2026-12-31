!> @defgroup FH5TB Fortran High Level Table (H5TB) Interface
!!
!! @see H5TB, C-HL API
!!
!! @see @ref H5TB_UG, User Guide
!!

!> @ingroup FH5TB
!!
!! @brief This module contains Fortran interfaces for H5TB.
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
#include "H5config_f.inc"
#ifdef H5_DOXYGEN
   MODULE H5TB
#else
   MODULE H5TB_CONST
#endif

  USE, INTRINSIC :: ISO_C_BINDING
  USE h5fortran_types
  USE hdf5

  !> Maximum length of a field name buffer returned by h5tbget_field_info_f.
  !! Matches HLTB_MAX_FIELD_LEN defined in H5TBpublic.h.
  !! Declare field_names character arrays with at least this length:
  !!   CHARACTER(LEN=HLTB_MAX_FIELD_LEN_F) :: field_names(nfields)
  INTEGER, PARAMETER :: HLTB_MAX_FIELD_LEN_F = 255

  INTERFACE h5tbwrite_field_name_f
#ifdef H5_DOXYGEN
     MODULE PROCEDURE h5tbwrite_field_name_f
#else
     MODULE PROCEDURE h5tbwrite_field_name_f_int
     MODULE PROCEDURE h5tbwrite_field_name_f_string
#endif
  END INTERFACE

  INTERFACE h5tbread_field_name_f
#ifdef H5_DOXYGEN
     MODULE PROCEDURE h5tbread_field_name_f
#else
     MODULE PROCEDURE h5tbread_field_name_f_int
     MODULE PROCEDURE h5tbread_field_name_f_string
#endif
  END INTERFACE

  INTERFACE h5tbwrite_field_index_f
#ifdef H5_DOXYGEN
     MODULE PROCEDURE h5tbwrite_field_index_f
#else
     MODULE PROCEDURE h5tbwrite_field_index_f_int
     MODULE PROCEDURE h5tbwrite_field_index_f_string
#endif
  END INTERFACE

  INTERFACE h5tbread_field_index_f
#ifdef H5_DOXYGEN
     MODULE PROCEDURE h5tbread_field_index_f
#else
     MODULE PROCEDURE h5tbread_field_index_f_int
     MODULE PROCEDURE h5tbread_field_index_f_string
#endif
  END INTERFACE

  INTERFACE h5tbinsert_field_f
#ifdef H5_DOXYGEN
     MODULE PROCEDURE h5tbinsert_field_f
#else
     MODULE PROCEDURE h5tbinsert_field_f_int
     MODULE PROCEDURE h5tbinsert_field_f_string
#endif
  END INTERFACE


#ifndef H5_DOXYGEN

  INTERFACE h5tbmake_table_f
     MODULE PROCEDURE h5tbmake_table_f90
     MODULE PROCEDURE h5tbmake_table_ptr_f
  END INTERFACE

#endif

CONTAINS

#ifndef H5_DOXYGEN
  ! Helpers shared by the specific routines here and in the generated module

  INTEGER FUNCTION h5tbwrite_field_name_impl(loc_id, dset_name, field_name, start, nrecords, type_size, buf) RESULT(errcode)
    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    CHARACTER(LEN=*), INTENT(in) :: field_name
    INTEGER(hsize_t), INTENT(in) :: start
    INTEGER(hsize_t), INTENT(in) :: nrecords
    INTEGER(size_t),  INTENT(in) :: type_size
    TYPE(C_PTR),      INTENT(in) :: buf

    INTEGER(SIZE_T), DIMENSION(1:1) :: c_sizes

    INTERFACE
       INTEGER(C_INT) FUNCTION H5TBwrite_fields_name(loc_id, dset_name, field_names, start, nrecords, type_size, &
            field_offset, dst_sizes, buf) BIND(C, NAME='H5TBwrite_fields_name')
         IMPORT :: C_CHAR, C_INT, C_PTR
         IMPORT :: HID_T, HSIZE_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: dset_name
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: field_names
         INTEGER(HSIZE_T), VALUE :: start
         INTEGER(HSIZE_T), VALUE :: nrecords
         INTEGER(SIZE_T), VALUE :: type_size
         TYPE(C_PTR), VALUE :: field_offset
         INTEGER(SIZE_T), DIMENSION(*) :: dst_sizes
         TYPE(C_PTR), VALUE :: buf
       END FUNCTION H5TBwrite_fields_name
    END INTERFACE

    ! A single field is transferred, so the buffer holds just that field at offset zero
    c_sizes(1) = type_size

    errcode = INT(H5TBwrite_fields_name(loc_id, TRIM(dset_name)//C_NULL_CHAR, TRIM(field_name)//C_NULL_CHAR, &
         start, nrecords, type_size, C_NULL_PTR, c_sizes, buf))

  END FUNCTION h5tbwrite_field_name_impl

  INTEGER FUNCTION h5tbread_field_name_impl(loc_id, dset_name, field_name, start, nrecords, type_size, buf) RESULT(errcode)
    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    CHARACTER(LEN=*), INTENT(in) :: field_name
    INTEGER(hsize_t), INTENT(in) :: start
    INTEGER(hsize_t), INTENT(in) :: nrecords
    INTEGER(size_t),  INTENT(in) :: type_size
    TYPE(C_PTR),      INTENT(in) :: buf

    INTEGER(SIZE_T), DIMENSION(1:1) :: c_sizes

    INTERFACE
       INTEGER(C_INT) FUNCTION H5TBread_fields_name(loc_id, dset_name, field_names, start, nrecords, type_size, &
            field_offset, dst_sizes, buf) BIND(C, NAME='H5TBread_fields_name')
         IMPORT :: C_CHAR, C_INT, C_PTR
         IMPORT :: HID_T, HSIZE_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: dset_name
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: field_names
         INTEGER(HSIZE_T), VALUE :: start
         INTEGER(HSIZE_T), VALUE :: nrecords
         INTEGER(SIZE_T), VALUE :: type_size
         TYPE(C_PTR), VALUE :: field_offset
         INTEGER(SIZE_T), DIMENSION(*) :: dst_sizes
         TYPE(C_PTR), VALUE :: buf
       END FUNCTION H5TBread_fields_name
    END INTERFACE

    ! A single field is transferred, so the buffer holds just that field at offset zero
    c_sizes(1) = type_size

    errcode = INT(H5TBread_fields_name(loc_id, TRIM(dset_name)//C_NULL_CHAR, TRIM(field_name)//C_NULL_CHAR, &
         start, nrecords, type_size, C_NULL_PTR, c_sizes, buf))

  END FUNCTION h5tbread_field_name_impl

  INTEGER FUNCTION h5tbwrite_field_index_impl(loc_id, dset_name, field_index, start, nrecords, type_size, buf) RESULT(errcode)
    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER,          INTENT(in) :: field_index
    INTEGER(hsize_t), INTENT(in) :: start
    INTEGER(hsize_t), INTENT(in) :: nrecords
    INTEGER(size_t),  INTENT(in) :: type_size
    TYPE(C_PTR),      INTENT(in) :: buf

    INTEGER(SIZE_T), DIMENSION(1:1) :: c_sizes
    INTEGER(C_INT), DIMENSION(1:1) :: c_index

    INTERFACE
       INTEGER(C_INT) FUNCTION H5TBwrite_fields_index(loc_id, dset_name, nfields, field_index, start, nrecords, type_size, &
            field_offset, dst_sizes, buf) BIND(C, NAME='H5TBwrite_fields_index')
         IMPORT :: C_CHAR, C_INT, C_PTR
         IMPORT :: HID_T, HSIZE_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: dset_name
         INTEGER(HSIZE_T), VALUE :: nfields
         INTEGER(C_INT), DIMENSION(*) :: field_index
         INTEGER(HSIZE_T), VALUE :: start
         INTEGER(HSIZE_T), VALUE :: nrecords
         INTEGER(SIZE_T), VALUE :: type_size
         TYPE(C_PTR), VALUE :: field_offset
         INTEGER(SIZE_T), DIMENSION(*) :: dst_sizes
         TYPE(C_PTR), VALUE :: buf
       END FUNCTION H5TBwrite_fields_index
    END INTERFACE

    ! A single field is transferred, so the buffer holds just that field at offset zero
    c_sizes(1) = type_size
    ! C field indices start at 0
    c_index(1) = INT(field_index, C_INT) - 1_C_INT

    errcode = INT(H5TBwrite_fields_index(loc_id, TRIM(dset_name)//C_NULL_CHAR, 1_HSIZE_T, c_index, &
         start, nrecords, type_size, C_NULL_PTR, c_sizes, buf))

  END FUNCTION h5tbwrite_field_index_impl

  INTEGER FUNCTION h5tbread_field_index_impl(loc_id, dset_name, field_index, start, nrecords, type_size, buf) RESULT(errcode)
    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER,          INTENT(in) :: field_index
    INTEGER(hsize_t), INTENT(in) :: start
    INTEGER(hsize_t), INTENT(in) :: nrecords
    INTEGER(size_t),  INTENT(in) :: type_size
    TYPE(C_PTR),      INTENT(in) :: buf

    INTEGER(SIZE_T), DIMENSION(1:1) :: c_sizes
    INTEGER(C_INT), DIMENSION(1:1) :: c_index

    INTERFACE
       INTEGER(C_INT) FUNCTION H5TBread_fields_index(loc_id, dset_name, nfields, field_index, start, nrecords, type_size, &
            field_offset, dst_sizes, buf) BIND(C, NAME='H5TBread_fields_index')
         IMPORT :: C_CHAR, C_INT, C_PTR
         IMPORT :: HID_T, HSIZE_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: dset_name
         INTEGER(HSIZE_T), VALUE :: nfields
         INTEGER(C_INT), DIMENSION(*) :: field_index
         INTEGER(HSIZE_T), VALUE :: start
         INTEGER(HSIZE_T), VALUE :: nrecords
         INTEGER(SIZE_T), VALUE :: type_size
         TYPE(C_PTR), VALUE :: field_offset
         INTEGER(SIZE_T), DIMENSION(*) :: dst_sizes
         TYPE(C_PTR), VALUE :: buf
       END FUNCTION H5TBread_fields_index
    END INTERFACE

    ! A single field is transferred, so the buffer holds just that field at offset zero
    c_sizes(1) = type_size
    ! C field indices start at 0
    c_index(1) = INT(field_index, C_INT) - 1_C_INT

    errcode = INT(H5TBread_fields_index(loc_id, TRIM(dset_name)//C_NULL_CHAR, 1_HSIZE_T, c_index, &
         start, nrecords, type_size, C_NULL_PTR, c_sizes, buf))

  END FUNCTION h5tbread_field_index_impl

  INTEGER FUNCTION h5tbinsert_field_impl(loc_id, dset_name, field_name, field_type, field_index, buf) RESULT(errcode)
    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    CHARACTER(LEN=*), INTENT(in) :: field_name
    INTEGER(hid_t),   INTENT(in) :: field_type
    INTEGER,          INTENT(in) :: field_index
    TYPE(C_PTR),      INTENT(in) :: buf

    INTERFACE
       INTEGER(C_INT) FUNCTION H5TBinsert_field(loc_id, dset_name, field_name, field_type, position, fill_data, buf) &
            BIND(C, NAME='H5TBinsert_field')
         IMPORT :: C_CHAR, C_INT, C_PTR
         IMPORT :: HID_T, HSIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: dset_name
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: field_name
         INTEGER(HID_T), VALUE :: field_type
         INTEGER(HSIZE_T), VALUE :: position
         TYPE(C_PTR), VALUE :: fill_data
         TYPE(C_PTR), VALUE :: buf
       END FUNCTION H5TBinsert_field
    END INTERFACE

    errcode = INT(H5TBinsert_field(loc_id, TRIM(dset_name)//C_NULL_CHAR, TRIM(field_name)//C_NULL_CHAR, &
         field_type, INT(field_index, HSIZE_T), C_NULL_PTR, buf))

  END FUNCTION h5tbinsert_field_impl

  INTEGER FUNCTION h5tbmake_table_impl(table_title, loc_id, dset_name, nfields, nrecords, type_size, &
       field_names, field_offset, field_types, chunk_size, fill_data, compress, data) RESULT(errcode)
    IMPLICIT NONE
    CHARACTER(LEN=*), INTENT(in) :: table_title
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER(hsize_t), INTENT(in) :: nfields
    INTEGER(hsize_t), INTENT(in) :: nrecords
    INTEGER(size_t),  INTENT(in) :: type_size
    CHARACTER(LEN=*), DIMENSION(1:nfields), INTENT(in) :: field_names
    INTEGER(size_t),  DIMENSION(1:nfields), INTENT(in) :: field_offset
    INTEGER(hid_t),   DIMENSION(1:nfields), INTENT(in) :: field_types
    INTEGER(hsize_t), INTENT(in) :: chunk_size
    TYPE(C_PTR),      INTENT(in) :: fill_data
    INTEGER,          INTENT(in) :: compress
    TYPE(C_PTR),      INTENT(in) :: data

    ! C takes the field names as an array of pointers to null-terminated strings
    CHARACTER(KIND=C_CHAR), DIMENSION(:,:), ALLOCATABLE, TARGET :: c_names
    TYPE(C_PTR), DIMENSION(:), ALLOCATABLE :: c_name_ptrs
    INTEGER(hsize_t) :: i
    INTEGER :: j, name_len

    INTERFACE
       INTEGER(C_INT) FUNCTION H5TBmake_table(table_title, loc_id, dset_name, nfields, nrecords, type_size, &
            field_names, field_offset, field_types, chunk_size, fill_data, compress, buf) &
            BIND(C, NAME='H5TBmake_table')
         IMPORT :: C_CHAR, C_INT, C_PTR
         IMPORT :: HID_T, HSIZE_T, SIZE_T
         IMPLICIT NONE
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: table_title
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: dset_name
         INTEGER(HSIZE_T), VALUE :: nfields
         INTEGER(HSIZE_T), VALUE :: nrecords
         INTEGER(SIZE_T), VALUE :: type_size
         TYPE(C_PTR), DIMENSION(*) :: field_names
         INTEGER(SIZE_T), DIMENSION(*) :: field_offset
         INTEGER(HID_T), DIMENSION(*) :: field_types
         INTEGER(HSIZE_T), VALUE :: chunk_size
         TYPE(C_PTR), VALUE :: fill_data
         INTEGER(C_INT), VALUE :: compress
         TYPE(C_PTR), VALUE :: buf
       END FUNCTION H5TBmake_table
    END INTERFACE

    ALLOCATE(c_names(1:LEN(field_names)+1, 1:MAX(nfields, 1_HSIZE_T)), c_name_ptrs(1:MAX(nfields, 1_HSIZE_T)), STAT=errcode)
    IF(errcode .NE. 0)THEN
       errcode = -1
       RETURN
    ENDIF

    DO i = 1, nfields
       name_len = LEN_TRIM(field_names(i))
       DO j = 1, name_len
          c_names(j,i) = field_names(i)(j:j)
       ENDDO
       c_names(name_len+1,i) = C_NULL_CHAR
       c_name_ptrs(i) = C_LOC(c_names(1,i))
    ENDDO

    errcode = INT(H5TBmake_table(TRIM(table_title)//C_NULL_CHAR, loc_id, TRIM(dset_name)//C_NULL_CHAR, nfields, nrecords, &
         type_size, c_name_ptrs, field_offset, field_types, chunk_size, fill_data, INT(compress, C_INT), data))

    DEALLOCATE(c_names, c_name_ptrs)

  END FUNCTION h5tbmake_table_impl
#endif

!>
!! \ingroup FH5TB
!!
!! \brief Creates (DOES NOT WRITE) a dataset named \p dset_name attached to the object specified by the identifier \p loc_id.
!!
!! \attention  \fortran_obsolete
!!
!! \param table_title   The title of the table.
!! \param loc_id        Location identifier. The identifier may be that of a file or group.
!! \param dset_name     The name of the dataset to create.
!! \param nfields       The number of fields.
!! \param nrecords      The number of records.
!! \param type_size     The size in bytes of the structure associated with the table. Obtained with sizeof or storage_size.
!! \param field_names   An array containing the names of the fields.
!!                      Names longer than HLTB_MAX_FIELD_LEN_F - 1 characters
!!                      are silently truncated when read back by h5tbget_field_info_f().
!! \param field_offset  An array containing the offsets of the fields.
!! \param field_types   An array containing the type of the fields.
!! \param chunk_size    The chunk size.
!! \param compress      Flag that turns compression on or off.
!! \param errcode       \fortran_error
!!
!! See C API: @ref H5TBmake_table()
!!
#ifdef H5_DOXYGEN
  SUBROUTINE h5tbmake_table_f(&
#else
  SUBROUTINE h5tbmake_table_f90(&
#endif
       table_title,&
       loc_id,&
       dset_name,&
       nfields,&
       nrecords,&
       type_size,&
       field_names,&
       field_offset,&
       field_types,&
       chunk_size,&
       compress,&
       errcode )

    IMPLICIT NONE
    CHARACTER(LEN=*), INTENT(in) :: table_title
    INTEGER(hid_t)  , INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER(hsize_t), INTENT(in) :: nfields
    INTEGER(hsize_t), INTENT(in) :: nrecords
    INTEGER(size_t) , INTENT(in) :: type_size
    CHARACTER(LEN=*), DIMENSION(1:nfields), INTENT(in) :: field_names
    INTEGER(size_t) , DIMENSION(1:nfields), INTENT(in) :: field_offset
    INTEGER(hid_t),   DIMENSION(1:nfields), INTENT(in) :: field_types
    INTEGER(hsize_t), INTENT(in) :: chunk_size
    INTEGER,          INTENT(in) :: compress
    INTEGER :: errcode

    errcode = h5tbmake_table_impl(table_title, loc_id, dset_name, nfields, nrecords, type_size, &
         field_names, field_offset, field_types, chunk_size, C_NULL_PTR, compress, C_NULL_PTR)

#ifdef H5_DOXYGEN
  END SUBROUTINE h5tbmake_table_f
#else
  END SUBROUTINE h5tbmake_table_f90
#endif

!>
!! \ingroup FH5TB
!!
!! \brief Creates and writes a dataset named \p dset_name attached to the object specified by the identifier \p loc_id.
!!
!! \attention  \fortran_approved
!!
!! \param table_title   The title of the table
!! \param loc_id        Location identifier. The identifier may be that of a file or group.
!! \param dset_name     The name of the dataset to create
!! \param nfields       The number of fields
!! \param nrecords      The number of records
!! \param type_size     The size in bytes of the structure associated with the table; This value is obtained with sizeof().
!! \param field_names   An array containing the names of the fields.
!!                      Names longer than HLTB_MAX_FIELD_LEN_F - 1 characters
!!                      are silently truncated when read back by h5tbget_field_info_f().
!! \param field_offset  An array containing the offsets of the fields
!! \param field_types   An array containing the type of the fields
!! \param chunk_size    The chunk size
!! \param fill_data     Fill values data
!! \param compress      Flag that turns compression on or off
!! \param data	        Buffer with data to be written to the table
!! \param errcode       \fortran_error
!!
!! See C API: @ref H5TBmake_table()
!!
#ifdef H5_DOXYGEN
  SUBROUTINE h5tbmake_table_f(&
#else
  SUBROUTINE h5tbmake_table_ptr_f(&
#endif
       table_title,&
       loc_id,&
       dset_name,&
       nfields,&
       nrecords,&
       type_size,&
       field_names,&
       field_offset,&
       field_types,&
       chunk_size,&
       fill_data,&
       compress,&
       data,&
       errcode )

    USE ISO_C_BINDING
    IMPLICIT NONE
    CHARACTER(LEN=*), INTENT(in) :: table_title
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER(hsize_t), INTENT(in) :: nfields
    INTEGER(hsize_t), INTENT(in) :: nrecords
    INTEGER(size_t),  INTENT(in) :: type_size
    CHARACTER(LEN=*), DIMENSION(1:nfields), INTENT(in) :: field_names
    INTEGER(size_t),  DIMENSION(1:nfields), INTENT(in) :: field_offset
    INTEGER(hid_t),   DIMENSION(1:nfields), INTENT(in) :: field_types
    INTEGER :: errcode
    INTEGER(hsize_t), INTENT(in) :: chunk_size
    TYPE(C_PTR), INTENT(in) :: fill_data
    INTEGER,          INTENT(in) :: compress
    TYPE(C_PTR), INTENT(in) :: data

    errcode = h5tbmake_table_impl(table_title, loc_id, dset_name, nfields, nrecords, type_size, &
         field_names, field_offset, field_types, chunk_size, fill_data, compress, data)

#ifdef H5_DOXYGEN
   END SUBROUTINE h5tbmake_table_f
#else
   END SUBROUTINE h5tbmake_table_ptr_f
#endif
!>
!! \ingroup FH5TB
!!
!! \brief Reads a table.
!!
!! \param loc_id     Location identifier. The identifier may be that of a file or group.
!! \param dset_name  The name of the dataset to read
!! \param nfields    Number of fields, i.e., size of dst_offset and dst_sizes arrays.
!! \param dst_size   The size of the structure type, as calculated by sizeof or storage_size
!! \param dst_offset An array containing the offsets of the fields. These offsets can be calculated with H5OFFSETOF.
!! \param dst_sizes  An array containing the sizes of the fields. These sizes can be calculated with sizeof or storage_size.
!! \param dst_buf    Pointer to buffer with data.
!! \param errcode    \fortran_error
!!
!! See C API: @ref H5TBread_table()
!!
  SUBROUTINE h5tbread_table_f(loc_id, dset_name, nfields, dst_size, dst_offset, &
       dst_sizes, dst_buf, errcode)

    USE ISO_C_BINDING
    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER(hsize_t), INTENT(in) :: nfields
    INTEGER(size_t),  INTENT(in) :: dst_size
    INTEGER(size_t),  DIMENSION(1:nfields), INTENT(in) :: dst_offset
    INTEGER(size_t),  DIMENSION(1:nfields), INTENT(in) :: dst_sizes
    TYPE(C_PTR)                                        :: dst_buf !!! do not use INTENT, causes NAG to segfault in C APIs
    INTEGER :: errcode


    INTERFACE
       INTEGER(C_INT) FUNCTION H5TBread_table(loc_id, dset_name, dst_size, dst_offset, dst_sizes, dst_buf) &
            BIND(C, NAME='H5TBread_table')
         IMPORT :: C_CHAR, C_INT, C_PTR
         IMPORT :: HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: dset_name
         INTEGER(SIZE_T), VALUE :: dst_size
         INTEGER(SIZE_T), DIMENSION(*) :: dst_offset
         INTEGER(SIZE_T), DIMENSION(*) :: dst_sizes
         TYPE(C_PTR), VALUE :: dst_buf
       END FUNCTION H5TBread_table
    END INTERFACE

    errcode = INT(H5TBread_table(loc_id, TRIM(dset_name)//C_NULL_CHAR, dst_size, dst_offset, dst_sizes, dst_buf))

  END SUBROUTINE h5tbread_table_f

#ifdef H5_DOXYGEN
!>
!! \ingroup FH5TB
!!
!! \brief Overwrites field.
!!
!! \param loc_id      Location identifier. The identifier may be that of a file or group.
!! \param dset_name   The name of the dataset to overwrite
!! \param field_name  The names of the fields to write
!! \param start       The zero index record to start writing
!! \param nrecords    The number of records to write
!! \param type_size   The size of the structure type, as calculated by sizeof or storage_size.
!! \param buf         Buffer with data.
!! \param errcode     \fortran_error
!!
!! See similar C API: @ref H5TBwrite_fields_name()
!!
  SUBROUTINE h5tbwrite_field_name_f(&
#else
  SUBROUTINE h5tbwrite_field_name_f_int(&
#endif
       loc_id,&
       dset_name,&
       field_name,&
       start,&
       nrecords,&
       type_size,&
       buf,&
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    CHARACTER(LEN=*), INTENT(in) :: field_name
    INTEGER(hsize_t), INTENT(in) :: start
    INTEGER(hsize_t), INTENT(in) :: nrecords
    INTEGER(size_t),  INTENT(in) :: type_size
#ifdef H5_DOXYGEN
    TYPE(TYPE), INTENT(in), DIMENSION(*) :: buf
#else
    INTEGER, INTENT(in), DIMENSION(*), TARGET :: buf
#endif
    INTEGER :: errcode
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1))

    errcode = h5tbwrite_field_name_impl(loc_id,dset_name,field_name,&
         start,nrecords,type_size,f_ptr)
#ifdef H5_DOXYGEN
  END SUBROUTINE h5tbwrite_field_name_f
#else
  END SUBROUTINE h5tbwrite_field_name_f_int

  SUBROUTINE h5tbwrite_field_name_f_string(loc_id,&
       dset_name,&
       field_name,&
       start,&
       nrecords,&
       type_size,&
       buf,&
       errcode )

    IMPLICIT NONE

    INTEGER(hid_t),   INTENT(in) :: loc_id                           ! file or group identifier
    CHARACTER(LEN=*), INTENT(in) :: dset_name                        ! name of the dataset
    CHARACTER(LEN=*), INTENT(in) :: field_name                       ! name of the field
    INTEGER(hsize_t), INTENT(in) :: start                            ! start record
    INTEGER(hsize_t), INTENT(in) :: nrecords                         ! records
    INTEGER(size_t),  INTENT(in) :: type_size                        ! type size
    CHARACTER(LEN=*), INTENT(in), DIMENSION(*), TARGET :: buf        ! data buffer
    INTEGER :: errcode                                               ! error code
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1)(1:1))


    errcode = h5tbwrite_field_name_impl(loc_id,dset_name,field_name,&
         start,nrecords,type_size,f_ptr)

  END SUBROUTINE h5tbwrite_field_name_f_string
#endif

#ifdef H5_DOXYGEN
!>
!! \ingroup FH5TB
!!
!! \brief Reads one or several fields. The fields are identified by name.
!!
!! \param loc_id      Location identifier. The identifier may be that of a file or group.
!! \param dset_name   The name of the dataset to read.
!! \param field_name  An array containing the names of the fields to read.
!! \param start       The start record to read from.
!! \param nrecords    The number of records to read.
!! \param type_size   The size in bytes of the structure associated with the table.  Obtained with sizeof or storage_size.
!! \param buf         Buffer with data
!! \param errcode     \fortran_error
!!
!! See similar C API: @ref H5TBread_fields_name()
!!
  SUBROUTINE h5tbread_field_name_f(&
#else
  SUBROUTINE h5tbread_field_name_f_int(&
#endif
       loc_id,&
       dset_name,&
       field_name,&
       start,&
       nrecords,&
       type_size,&
       buf,&
       errcode )

    IMPLICIT NONE

    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    CHARACTER(LEN=*), INTENT(in) :: field_name
    INTEGER(hsize_t), INTENT(in) :: start
    INTEGER(hsize_t), INTENT(in) :: nrecords
    INTEGER(size_t),  INTENT(in) :: type_size
#ifdef H5_DOXYGEN
    TYPE(TYPE), INTENT(INOUT), DIMENSION(*):: buf
#else
    INTEGER, INTENT(INOUT), DIMENSION(*), TARGET :: buf
#endif
    INTEGER :: errcode
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1))


    errcode = h5tbread_field_name_impl(loc_id,dset_name,field_name,&
         start,nrecords,type_size,f_ptr)

#ifdef H5_DOXYGEN
  END SUBROUTINE h5tbread_field_name_f
#else
  END SUBROUTINE h5tbread_field_name_f_int

  SUBROUTINE h5tbread_field_name_f_string(loc_id,&
       dset_name,&
       field_name,&
       start,&
       nrecords,&
       type_size,&
       buf,&
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    CHARACTER(LEN=*), INTENT(in) :: field_name
    INTEGER(hsize_t), INTENT(in) :: start
    INTEGER(hsize_t), INTENT(in) :: nrecords
    INTEGER(size_t),  INTENT(in) :: type_size
    CHARACTER(LEN=*), INTENT(INOUT), DIMENSION(*), TARGET :: buf
    INTEGER :: errcode
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1)(1:1))


    errcode = h5tbread_field_name_impl(loc_id,dset_name,field_name,&
         start,nrecords,type_size,f_ptr)

  END SUBROUTINE h5tbread_field_name_f_string
#endif

#ifdef H5_DOXYGEN
!>
!! \ingroup FH5TB
!!
!! \brief Overwrites a field.
!!
!! \param loc_id       Location identifier. The identifier may be that of a file or group.
!! \param dset_name    The name of the dataset to overwrite.
!! \param field_index  The indexe of the fields to write.
!! \param start        The zero based index record to start writing.
!! \param nrecords     The number of records to write.
!! \param type_size    The size of the structure type, as calculated by sizeof or storage_size.
!! \param buf	       Buffer with data.
!! \param errcode      \fortran_error
!!
!! See similar C API: @ref H5TBwrite_fields_index()
!!
  SUBROUTINE h5tbwrite_field_index_f(&
#else
  SUBROUTINE h5tbwrite_field_index_f_int(&
#endif
       loc_id,&
       dset_name,&
       field_index,&
       start,&
       nrecords,&
       type_size,&
       buf,&
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER, INTENT(in) :: field_index
    INTEGER(hsize_t), INTENT(in) :: start
    INTEGER(hsize_t), INTENT(in) :: nrecords
    INTEGER(size_t),  INTENT(in) :: type_size
#ifdef H5_DOXYGEN
    INTEGER, INTENT(in), DIMENSION(*) :: buf
#else
    INTEGER, INTENT(in), DIMENSION(*), TARGET :: buf
#endif
    INTEGER :: errcode
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1))


    errcode = h5tbwrite_field_index_impl(loc_id,dset_name,field_index,&
         start,nrecords,type_size,f_ptr)

#ifdef H5_DOXYGEN
  END SUBROUTINE h5tbwrite_field_index_f
#else
  END SUBROUTINE h5tbwrite_field_index_f_int

  SUBROUTINE h5tbwrite_field_index_f_string(loc_id,&
       dset_name,&
       field_index,&
       start,&
       nrecords,&
       type_size,&
       buf,&
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER, INTENT(in) :: field_index
    INTEGER(hsize_t), INTENT(in) :: start
    INTEGER(hsize_t), INTENT(in) :: nrecords
    INTEGER(size_t),  INTENT(in) :: type_size
    CHARACTER(LEN=*), INTENT(in), DIMENSION(*), TARGET :: buf
    INTEGER :: errcode
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1)(1:1))

    errcode = h5tbwrite_field_index_impl(loc_id,dset_name,field_index,&
         start,nrecords,type_size,f_ptr)

  END SUBROUTINE h5tbwrite_field_index_f_string
#endif

#ifdef H5_DOXYGEN
!>
!! \ingroup FH5TB
!!
!! \brief Reads field. The fields are identified by index.
!!
!! \param loc_id       Location identifier. The identifier may be that of a file or group.
!! \param dset_name    The name of the dataset to read.
!! \param field_index  The indexes of the fields to read.
!! \param start        The start record to read from.
!! \param nrecords     The number of records to read.
!! \param type_size    The size in bytes of the structure associated with the table. Obtained with sizeof or storage_size.
!! \param buf          Buffer with data.
!! \param errcode      \fortran_error
!!
!! See similar C API: @ref H5TBread_fields_index()
!!
  SUBROUTINE h5tbread_field_index_f(&
#else
  SUBROUTINE h5tbread_field_index_f_int(&
#endif
       loc_id,&
       dset_name,&
       field_index,&
       start,&
       nrecords,&
       type_size,&
       buf,&
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER, INTENT(in) :: field_index
    INTEGER(hsize_t), INTENT(in) :: start
    INTEGER(hsize_t), INTENT(in) :: nrecords
    INTEGER(size_t),  INTENT(in) :: type_size
#ifdef H5_DOXYGEN
    TYPE(TYPE), INTENT(INOUT), DIMENSION(*) :: buf
#else
    INTEGER, INTENT(INOUT), DIMENSION(*), TARGET :: buf
#endif
    INTEGER :: errcode
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1))

    errcode = h5tbread_field_index_impl(loc_id,dset_name,field_index,&
         start,nrecords,type_size,f_ptr)
#ifdef H5_DOXYGEN
  END SUBROUTINE h5tbread_field_index_f
#else
  END SUBROUTINE h5tbread_field_index_f_int

  SUBROUTINE h5tbread_field_index_f_string(loc_id,&
       dset_name,&
       field_index,&
       start,&
       nrecords,&
       type_size,&
       buf,&
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER, INTENT(in) :: field_index
    INTEGER(hsize_t), INTENT(in) :: start
    INTEGER(hsize_t), INTENT(in) :: nrecords
    INTEGER(size_t),  INTENT(in) :: type_size
    CHARACTER(LEN=*), INTENT(INOUT), DIMENSION(*), TARGET :: buf
    INTEGER :: errcode
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1)(1:1))

    errcode = h5tbread_field_index_impl(loc_id,dset_name,field_index,&
         start,nrecords,type_size,f_ptr)

  END SUBROUTINE h5tbread_field_index_f_string
#endif

#ifdef H5_DOXYGEN
!>
!! \ingroup FH5TB
!!
!! \brief Insert a new field into a table.
!!
!! \param loc_id     Location identifier. The identifier may be that of a file or group.
!! \param dset_name  The name of the table.
!! \param field_name The name of the field to insert.
!! \param field_type The data type of the field.
!! \param position   The zero based index position where to insert the field.
!! \param buf	     Buffer with data.
!! \param errcode    \fortran_error
!!
!! See C API: @ref H5TBinsert_field()
!!
  SUBROUTINE h5tbinsert_field_f(&
#else
  SUBROUTINE h5tbinsert_field_f_int(&
#endif
       loc_id,&
       dset_name,&
       field_name,&
       field_type,&
       position,&
       buf,&
       errcode )
    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    CHARACTER(LEN=*), INTENT(in) :: field_name
    INTEGER(hid_t), INTENT(in)   :: field_type
    INTEGER, INTENT(in) :: position
#ifdef H5_DOXYGEN
    TYPE(TYPE), INTENT(in), DIMENSION(*) :: buf
#else
    INTEGER, INTENT(in), DIMENSION(*), TARGET :: buf
#endif
    INTEGER :: errcode

    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1))


    errcode = h5tbinsert_field_impl(loc_id,dset_name,field_name,&
         field_type,position,f_ptr)

#ifdef H5_DOXYGEN
  END SUBROUTINE h5tbinsert_field_f
#else
  END SUBROUTINE h5tbinsert_field_f_int

  SUBROUTINE h5tbinsert_field_f_string(loc_id,&
       dset_name,&
       field_name,&
       field_type,&
       position,&
       buf,&
       errcode )
    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    CHARACTER(LEN=*), INTENT(in) :: field_name
    INTEGER(hid_t), INTENT(in)   :: field_type
    INTEGER, INTENT(in) :: position
    CHARACTER(LEN=*), INTENT(in), DIMENSION(*), TARGET :: buf
    INTEGER :: errcode

    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(buf(1)(1:1))


    errcode = h5tbinsert_field_impl(loc_id,dset_name,field_name,&
         field_type,position,f_ptr)

  END SUBROUTINE h5tbinsert_field_f_string
#endif

!>
!! \ingroup FH5TB
!!
!! \brief Deletes a field from a table.
!!
!! \param loc_id	Location identifier. The identifier may be that of a file or group.
!! \param dset_name	The name of the table.
!! \param field_name	The name of the field to delete.
!! \param errcode       \fortran_error
!!
!! See C API: @ref H5TBdelete_field()
!!
  SUBROUTINE h5tbdelete_field_f(loc_id,&
       dset_name,&
       field_name,&
       errcode )
    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    CHARACTER(LEN=*), INTENT(in) :: field_name
    INTEGER :: errcode


    INTERFACE
       INTEGER(C_INT) FUNCTION H5TBdelete_field(loc_id, dset_name, field_name) BIND(C, NAME='H5TBdelete_field')
         IMPORT :: C_CHAR, C_INT
         IMPORT :: HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: dset_name
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: field_name
       END FUNCTION H5TBdelete_field
    END INTERFACE

    errcode = INT(H5TBdelete_field(loc_id, TRIM(dset_name)//C_NULL_CHAR, TRIM(field_name)//C_NULL_CHAR))

  END SUBROUTINE h5tbdelete_field_f
!>
!! \ingroup FH5TB
!!
!! \brief Gets the table dimensions.
!!
!! \param loc_id    Location identifier. The identifier may be that of a file or group.
!! \param dset_name The name of the dataset to read.
!! \param nfields   The number of fields.
!! \param nrecords  The number of records.
!! \param errcode   \fortran_error
!!
!! See C API: @ref H5TBget_table_info()
!!
  SUBROUTINE h5tbget_table_info_f(loc_id,&
       dset_name,&
       nfields,&
       nrecords,&
       errcode )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER(hsize_t), INTENT(inout):: nfields
    INTEGER(hsize_t), INTENT(inout):: nrecords
    INTEGER :: errcode

    INTEGER(HSIZE_T) :: c_nfields, c_nrecords

    INTERFACE
       INTEGER(C_INT) FUNCTION H5TBget_table_info(loc_id, dset_name, nfields, nrecords) &
            BIND(C, NAME='H5TBget_table_info')
         IMPORT :: C_CHAR, C_INT
         IMPORT :: HID_T, HSIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: dset_name
         INTEGER(HSIZE_T) :: nfields
         INTEGER(HSIZE_T) :: nrecords
       END FUNCTION H5TBget_table_info
    END INTERFACE

    errcode = INT(H5TBget_table_info(loc_id, TRIM(dset_name)//C_NULL_CHAR, c_nfields, c_nrecords))
    IF(errcode .LT. 0) RETURN

    nfields  = c_nfields
    nrecords = c_nrecords

  END SUBROUTINE h5tbget_table_info_f

!>
!! \ingroup FH5TB
!!
!! \brief Gets information about a table.
!!
!! \param loc_id        Location identifier. The identifier may be that of a file or group.
!! \param dset_name     The name of the dataset to read.
!! \param nfields       The number of fields.
!! \param field_names   An array of character buffers to receive the field names.
!!                      Each element must be declared with at least HLTB_MAX_FIELD_LEN_F
!!                      characters. Field names longer than HLTB_MAX_FIELD_LEN_F - 1
!!                      characters are silently truncated. A truncated name may
!!                      inadvertently match a different, shorter field when subsequently
!!                      passed to h5tbread_fields_name_f() or h5tbwrite_fields_name_f().
!! \param field_sizes   An array containing the size of the fields.
!! \param field_offsets An array containing the offsets of the fields.
!! \param type_size     The size of the HDF5 datatype associated with the table
!!                      (i.e., the size in bytes of the HDF5 compound datatype used to define a row, or record, in the table).
!! \param errcode       \fortran_error
!! \param maxlen_out    Maximum character length of the field names.
!!
!! See C API: @ref H5TBget_field_info()
!!
  SUBROUTINE h5tbget_field_info_f(loc_id,&
       dset_name,&
       nfields,&
       field_names,&
       field_sizes,&
       field_offsets,&
       type_size,&
       errcode, maxlen_out )

    IMPLICIT NONE
    INTEGER(hid_t),   INTENT(in) :: loc_id
    CHARACTER(LEN=*), INTENT(in) :: dset_name
    INTEGER(hsize_t), INTENT(in) :: nfields
    CHARACTER(LEN=*), DIMENSION(nfields), INTENT(inout) :: field_names
    INTEGER(size_t),  DIMENSION(nfields), INTENT(inout) :: field_sizes
    INTEGER(size_t),  DIMENSION(nfields), INTENT(inout) :: field_offsets
    INTEGER(size_t),  INTENT(inout):: type_size
    INTEGER :: errcode
    INTEGER(size_t), OPTIONAL :: maxlen_out

    ! C fills an array of caller-allocated strings, each long enough for any field name
    INTEGER, PARAMETER :: max_field_len = 255
    CHARACTER(KIND=C_CHAR), DIMENSION(:,:), ALLOCATABLE, TARGET :: c_names
    TYPE(C_PTR), DIMENSION(:), ALLOCATABLE :: c_name_ptrs
    INTEGER(hsize_t) :: i
    INTEGER(size_t) :: c_maxlen_out, name_len
    INTEGER(hsize_t) :: table_nfields, table_nrecords
    INTEGER :: j

    INTERFACE
       INTEGER(C_INT) FUNCTION H5TBget_table_info(loc_id, dset_name, nfields, nrecords) &
            BIND(C, NAME='H5TBget_table_info')
         IMPORT :: C_CHAR, C_INT
         IMPORT :: HID_T, HSIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: dset_name
         INTEGER(HSIZE_T) :: nfields
         INTEGER(HSIZE_T) :: nrecords
       END FUNCTION H5TBget_table_info
    END INTERFACE
    INTERFACE
       INTEGER(C_INT) FUNCTION H5TBget_field_info(loc_id, dset_name, field_names, field_sizes, field_offsets, type_size) &
            BIND(C, NAME='H5TBget_field_info')
         IMPORT :: C_CHAR, C_INT, C_PTR
         IMPORT :: HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: loc_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: dset_name
         TYPE(C_PTR), DIMENSION(*) :: field_names
         INTEGER(SIZE_T), DIMENSION(*) :: field_sizes
         INTEGER(SIZE_T), DIMENSION(*) :: field_offsets
         INTEGER(SIZE_T) :: type_size
       END FUNCTION H5TBget_field_info
    END INTERFACE

    ! C fills an entry for every field of the table, so the caller's arrays must hold them all
    errcode = INT(H5TBget_table_info(loc_id, TRIM(dset_name)//C_NULL_CHAR, table_nfields, table_nrecords))
    IF(errcode .LT. 0) RETURN
    IF(table_nfields .GT. nfields)THEN
       errcode = -1
       RETURN
    ENDIF

    ALLOCATE(c_names(1:max_field_len, 1:MAX(nfields, 1_HSIZE_T)), c_name_ptrs(1:MAX(nfields, 1_HSIZE_T)), STAT=errcode)
    IF(errcode .NE. 0)THEN
       errcode = -1
       RETURN
    ENDIF
    c_names(:,:) = C_NULL_CHAR
    DO i = 1, nfields
       c_name_ptrs(i) = C_LOC(c_names(1,i))
    ENDDO

    errcode = INT(H5TBget_field_info(loc_id, TRIM(dset_name)//C_NULL_CHAR, c_name_ptrs, field_sizes, field_offsets, type_size))

    IF(errcode .GE. 0)THEN
       c_maxlen_out = 0
       DO i = 1, nfields
          name_len = 0
          DO j = 1, max_field_len
             IF(c_names(j,i) .EQ. C_NULL_CHAR) EXIT
             name_len = name_len + 1
          ENDDO
          c_maxlen_out = MAX(c_maxlen_out, name_len)

          field_names(i) = ' '
          DO j = 1, MIN(INT(name_len), LEN(field_names(i)))
             field_names(i)(j:j) = c_names(j,i)
          ENDDO
       ENDDO
       IF(PRESENT(maxlen_out)) maxlen_out = c_maxlen_out
    ENDIF

    DEALLOCATE(c_names, c_name_ptrs)

  END SUBROUTINE h5tbget_field_info_f

#ifdef H5_DOXYGEN
END MODULE H5TB
#else
END MODULE H5TB_CONST
#endif






