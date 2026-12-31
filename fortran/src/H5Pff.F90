!> @defgroup FH5P Fortran Property List (H5P) Interface
!!
!! @see H5P, C-API
!!
!! @see @ref H5P_UG, User Guide
!!

!> @ingroup FH5P
!!
!! @brief This module contains Fortran interfaces for H5P functions.
!
! COPYRIGHT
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
!
! NOTES
!
!       _____ __  __ _____   ____  _____ _______       _   _ _______
!      |_   _|  \/  |  __ \ / __ \|  __ \__   __|/\   | \ | |__   __|
! ****   | | | \  / | |__) | |  | | |__) | | |  /  \  |  \| |  | |    ****
! ****   | | | |\/| |  ___/| |  | |  _  /  | | / /\ \ | . ` |  | |    ****
! ****  _| |_| |  | | |    | |__| | | \ \  | |/ ____ \| |\  |  | |    ****
!      |_____|_|  |_|_|     \____/|_|  \_\ |_/_/    \_\_| \_|  |_|
!
!  If you add a new H5P function you must add the function name to the
!  Windows dll file 'hdf5_fortrandll.def.in' in the fortran/src directory.
!  This is needed for Windows based operating systems.

#include <H5config_f.inc>

MODULE H5P

#ifdef H5_HAVE_PARALLEL
#ifdef H5_HAVE_MPI_F08
  USE MPI_F08, ONLY : MPI_INTEGER_KIND
#else
  USE MPI, ONLY : MPI_INTEGER_KIND
#endif
#endif
  USE H5GLOBAL
  USE H5fortkit

  PRIVATE h5pset_fapl_multi_l, h5pset_fapl_multi_s
  PRIVATE h5pset_fill_value_integer, h5pset_fill_value_char, h5pset_fill_value_ptr
  PRIVATE h5pget_fill_value_integer, h5pget_fill_value_char, h5pget_fill_value_ptr
  PRIVATE h5pset_integer, h5pset_char, h5pset_ptr
  PRIVATE h5pget_integer, h5pget_char, h5pget_ptr
  PRIVATE h5pregister_integer, h5pregister_ptr
  PRIVATE h5pinsert_integer, h5pinsert_char, h5pinsert_ptr
#ifdef H5_HAVE_PARALLEL
  PRIVATE MPI_INTEGER_KIND
  PRIVATE h5pset_fapl_mpio_f90, h5pget_fapl_mpio_f90
#ifdef H5_HAVE_MPI_F08
  PRIVATE h5pset_fapl_mpio_f08, h5pget_fapl_mpio_f08
#endif
#endif

#ifndef H5_DOXYGEN

  INTERFACE h5pset_fapl_multi_f
     MODULE PROCEDURE h5pset_fapl_multi_l
     MODULE PROCEDURE h5pset_fapl_multi_s
  END INTERFACE

  INTERFACE h5pset_fill_value_f
     MODULE PROCEDURE h5pset_fill_value_integer
     MODULE PROCEDURE h5pset_fill_value_char
     ! Recommended procedure:
     MODULE PROCEDURE h5pset_fill_value_ptr

  END INTERFACE

  INTERFACE h5pget_fill_value_f
     MODULE PROCEDURE h5pget_fill_value_integer
     MODULE PROCEDURE h5pget_fill_value_char
     ! Recommended procedure:
     MODULE PROCEDURE h5pget_fill_value_ptr

  END INTERFACE

  INTERFACE h5pset_f
     MODULE PROCEDURE h5pset_integer
     MODULE PROCEDURE h5pset_char
     ! Recommended procedure:
     MODULE PROCEDURE h5pset_ptr

  END INTERFACE

  INTERFACE h5pget_f
     MODULE PROCEDURE h5pget_integer
     MODULE PROCEDURE h5pget_char
     ! Recommended procedure:
     MODULE PROCEDURE h5pget_ptr
  END INTERFACE

  INTERFACE h5pregister_f
     MODULE PROCEDURE h5pregister_integer
     ! Recommended procedure:
     MODULE PROCEDURE h5pregister_ptr
  END INTERFACE

  INTERFACE h5pinsert_f
     MODULE PROCEDURE h5pinsert_integer
     MODULE PROCEDURE h5pinsert_char
     ! Recommended procedure:
     MODULE PROCEDURE h5pinsert_ptr
  END INTERFACE

  INTERFACE
     INTEGER(C_INT) FUNCTION H5Pset_fill_value(prp_id, type_id, fillvalue) &
          BIND(C, NAME='H5Pset_fill_value')
       IMPORT :: C_INT, C_PTR
       IMPORT :: HID_T
       IMPLICIT NONE
       INTEGER(hid_t), VALUE :: prp_id
       INTEGER(hid_t), VALUE :: type_id
       TYPE(C_PTR)   , VALUE :: fillvalue
     END FUNCTION H5Pset_fill_value
  END INTERFACE

  INTERFACE
     INTEGER(C_INT) FUNCTION H5Pget_fill_value(prp_id, type_id, fillvalue) &
          BIND(C, NAME='H5Pget_fill_value')
       IMPORT :: C_INT, C_PTR
       IMPORT :: HID_T
       IMPLICIT NONE
       INTEGER(hid_t), VALUE :: prp_id
       INTEGER(hid_t), VALUE :: type_id
       TYPE(C_PTR)   , VALUE :: fillvalue
     END FUNCTION H5Pget_fill_value
  END INTERFACE

  INTERFACE
     INTEGER(C_INT) FUNCTION H5Pset(prp_id, name, value) &
          BIND(C, NAME='H5Pset')
       IMPORT :: C_CHAR, C_FUNPTR, C_INT, C_PTR
       IMPORT :: HID_T, SIZE_T
       IMPLICIT NONE
       INTEGER(HID_T), VALUE :: prp_id
       CHARACTER(KIND=C_CHAR), DIMENSION(*) :: name
       TYPE(C_PTR), VALUE :: value
     END FUNCTION H5Pset
  END INTERFACE
  INTERFACE
     INTEGER(C_INT) FUNCTION H5Pget(prp_id, name, value) &
          BIND(C, NAME='H5Pget')
       IMPORT :: C_CHAR, C_FUNPTR, C_INT, C_PTR
       IMPORT :: HID_T, SIZE_T
       IMPLICIT NONE
       INTEGER(HID_T), VALUE :: prp_id
       CHARACTER(KIND=C_CHAR), DIMENSION(*) :: name
       TYPE(C_PTR), VALUE :: value
     END FUNCTION H5Pget
  END INTERFACE
  INTERFACE
     INTEGER(C_INT) FUNCTION H5Pregister2(class, name, size, value, create, set, get, prp_del, copy, cmp, close) &
          BIND(C, NAME='H5Pregister2')
       IMPORT :: C_CHAR, C_FUNPTR, C_INT, C_PTR
       IMPORT :: HID_T, SIZE_T
       IMPLICIT NONE
       INTEGER(HID_T), VALUE :: class
       CHARACTER(KIND=C_CHAR), DIMENSION(*) :: name
       INTEGER(SIZE_T), VALUE :: size
       TYPE(C_PTR), VALUE :: value
       TYPE(C_FUNPTR), VALUE :: create, set, get, prp_del, copy, cmp, close
     END FUNCTION H5Pregister2
  END INTERFACE
  INTERFACE
     INTEGER(C_INT) FUNCTION H5Pinsert2(plist, name, size, value, set, get, prp_del, copy, cmp, close) &
          BIND(C, NAME='H5Pinsert2')
       IMPORT :: C_CHAR, C_FUNPTR, C_INT, C_PTR
       IMPORT :: HID_T, SIZE_T
       IMPLICIT NONE
       INTEGER(HID_T), VALUE :: plist
       CHARACTER(KIND=C_CHAR), DIMENSION(*) :: name
       INTEGER(SIZE_T), VALUE :: size
       TYPE(C_PTR), VALUE :: value
       TYPE(C_FUNPTR), VALUE :: set, get, prp_del, copy, cmp, close
     END FUNCTION H5Pinsert2
  END INTERFACE

#endif

#ifdef H5_HAVE_PARALLEL

  INTERFACE h5pset_fapl_mpio_f
      MODULE PROCEDURE h5pset_fapl_mpio_f90
#ifdef H5_HAVE_MPI_F08
      MODULE PROCEDURE h5pset_fapl_mpio_f08
#endif
    END INTERFACE

  INTERFACE h5pget_fapl_mpio_f
    MODULE PROCEDURE h5pget_fapl_mpio_f90      
#ifdef H5_HAVE_MPI_F08  
    MODULE PROCEDURE h5pget_fapl_mpio_f08
#endif
  END INTERFACE

  INTERFACE H5Pset_mpi_params_f
    MODULE PROCEDURE H5Pset_mpi_params_f90
#ifdef H5_HAVE_MPI_F08
    MODULE PROCEDURE H5Pset_mpi_params_f08
#endif
  END INTERFACE

  INTERFACE H5Pget_mpi_params_f
    MODULE PROCEDURE H5Pget_mpi_params_f90
#ifdef H5_HAVE_MPI_F08
    MODULE PROCEDURE H5Pget_mpi_params_f08
#endif
  END INTERFACE

#ifdef H5_HAVE_SUBFILING_VFD
!> \addtogroup FH5P
!> @{

  !> @brief H5FD_subfiling_params_t derived type used in the subfiling VFD.
  TYPE, BIND(C) :: H5FD_subfiling_params_t
    INTEGER(C_INT)    :: ioc_selection !< Method to select I/O concentrators
    INTEGER(C_INT64_T) :: stripe_size   !< Size (in bytes) of data stripes in subfiles
    INTEGER(C_INT32_T) :: stripe_count  !< Target number of subfiles to use
  END TYPE H5FD_subfiling_params_t

  !> @brief H5FD_subfiling_config_t derived type used in the subfiling VFD.
  TYPE, BIND(C) :: H5FD_subfiling_config_t
    INTEGER(C_INT32_T) :: magic                  !< Set to H5FD_SUBFILING_FAPL_MAGIC_F
    INTEGER(C_INT32_T) :: version                !< Set to H5FD_CURR_SUBFILING_FAPL_VERSION_F
    INTEGER(HID_T)     :: ioc_fapl_id            !< The FAPL setup with the stacked VFD to use for I/O concentrators
    LOGICAL(C_BOOL)    :: require_ioc            !< Whether to use the IOC VFD (currently must always be TRUE)
    TYPE(H5FD_subfiling_params_t) :: shared_cfg  !< Subfiling/IOC parameters (stripe size, stripe count, etc.)
  END TYPE H5FD_subfiling_config_t

  !> @brief H5FD_ioc_config_t derived type used in the IOC VFD (SUBFILING).
  TYPE, BIND(C) :: H5FD_ioc_config_t
    INTEGER(C_INT32_T) :: magic            !< Must be set to H5FD_IOC_FAPL_MAGIC_F
    INTEGER(C_INT32_T) :: version          !< Must be set to H5FD_IOC_CURR_FAPL_VERSION_F
    INTEGER(C_INT32_T) :: thread_pool_size !< Number of I/O concentrator worker threads to use
  END TYPE H5FD_ioc_config_t
!> @}
#endif
#endif

CONTAINS

!>
!! \ingroup FH5P
!!
!! \brief Creates a new property as an instance of a property list class.
!!
!! \param class  Type of the property class to be created. Possible values are:
!!               \li H5P_OBJECT_CREATE_F
!!               \li H5P_FILE_CREATE_F
!!               \li H5P_FILE_ACCESS_F
!!               \li H5P_DATASET_CREATE_F
!!               \li H5P_DATASET_ACCESS_F
!!               \li H5P_DATASET_XFER_F
!!               \li H5P_FILE_MOUNT_F
!!               \li H5P_GROUP_CREATE_F
!!               \li H5P_GROUP_ACCESS_F
!!               \li H5P_DATATYPE_CREATE_F
!!               \li H5P_DATATYPE_ACCESS_F
!!               \li H5P_STRING_CREATE_F
!!               \li H5P_ATTRIBUTE_CREATE _F
!!               \li H5P_OBJECT_COPY_F
!!               \li H5P_LINK_CREATE_F
!!               \li H5P_LINK_ACCESS_F
!! \param prp_id Property list identifier.
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pcreate()
!!
  SUBROUTINE h5pcreate_f(class, prp_id, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN)  :: class
    INTEGER(HID_T), INTENT(OUT) :: prp_id
    INTEGER       , INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(HID_T) FUNCTION H5Pcreate(class) BIND(C, NAME='H5Pcreate')
         IMPORT :: HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: class
       END FUNCTION H5Pcreate
    END INTERFACE

    prp_id = H5Pcreate(class)

    hdferr = 0
    IF(prp_id .LT. 0) hdferr = -1

  END SUBROUTINE h5pcreate_f

!>
!! \ingroup FH5P
!!
!! \brief Sets the dataset transfer property list status to TRUE or FALSE for initializing
!!        compound datatype members during write/read operations.
!!
!! \param prp_id Property list identifier.
!! \param flag   Status flag.
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pset_preserve()
!!
  SUBROUTINE h5pset_preserve_f(prp_id, flag, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    LOGICAL, INTENT(IN) ::  flag
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_preserve(prp_id, flag) BIND(C, NAME='H5Pset_preserve')
         IMPORT :: C_BOOL, C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         LOGICAL(C_BOOL), VALUE :: flag
       END FUNCTION H5Pset_preserve
    END INTERFACE

    hdferr = INT(H5Pset_preserve(prp_id, HD5c_bool(flag)))

  END SUBROUTINE h5pset_preserve_f

!>
!! \ingroup FH5P
!!
!! \brief Checks status of the dataset transfer property list.
!!
!! \param prp_id Property list identifier.
!! \param flag   Status flag.
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pget_preserve()
!!
  SUBROUTINE h5pget_preserve_f(prp_id, flag, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    LOGICAL, INTENT(OUT) ::  flag
    INTEGER, INTENT(OUT) :: hdferr
    INTEGER(C_INT) :: c_status

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_preserve(prp_id) BIND(C, NAME='H5Pget_preserve')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
       END FUNCTION H5Pget_preserve
    END INTERFACE

    c_status = H5Pget_preserve(prp_id)

    flag = c_status .GT. 0_C_INT
    hdferr = 0
    IF(c_status .LT. 0_C_INT) hdferr = -1

  END SUBROUTINE h5pget_preserve_f

!>
!! \ingroup FH5P
!!
!! \brief Returns the property list class for a property list.
!!
!! \param prp_id    Property list identifier.
!! \param classtype Property list class.
!! \param hdferr    \fortran_error
!!
!! See C API: @ref H5Pget_class()
!!
  SUBROUTINE h5pget_class_f(prp_id, classtype, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER(HID_T), INTENT(OUT) :: classtype
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(HID_T) FUNCTION H5Pget_class(prp_id) BIND(C, NAME='H5Pget_class')
         IMPORT :: HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
       END FUNCTION H5Pget_class
    END INTERFACE

    classtype = H5Pget_class(prp_id)

    hdferr = 0
    IF(classtype .LT. 0) hdferr = -1

  END SUBROUTINE h5pget_class_f

!>
!! \ingroup FH5P
!!
!! \brief Copies an existing property list to create a new property list
!!
!! \param prp_id     Property list identifier.
!! \param new_prp_id New property list identifier.
!! \param hdferr     \fortran_error
!!
!! See C API: @ref H5Pcopy()
!!
  SUBROUTINE h5pcopy_f(prp_id, new_prp_id, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER(HID_T), INTENT(OUT) :: new_prp_id
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(HID_T) FUNCTION H5Pcopy(prp_id) BIND(C, NAME='H5Pcopy')
         IMPORT :: HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
       END FUNCTION H5Pcopy
    END INTERFACE

    new_prp_id = H5Pcopy(prp_id)

    hdferr = 0
    IF(new_prp_id .LT. 0) hdferr = -1

  END SUBROUTINE h5pcopy_f

!>
!! \ingroup FH5P
!!
!! \brief Terminates access to a property list.
!!
!! \param prp_id Identifier of the property list to terminate access to.
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pclose()
!!
  SUBROUTINE h5pclose_f(prp_id, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pclose(prp_id) &
            BIND(C,NAME='H5Pclose')
         IMPORT :: C_INT
         IMPORT :: HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
       END FUNCTION H5Pclose
    END INTERFACE

    hdferr = INT(H5Pclose(prp_id))
  END SUBROUTINE h5pclose_f

!>
!! \ingroup FH5P
!!
!! \brief Sets the size of the chunks used to store
!!       a chunked layout dataset.
!!
!! \param prp_id Dataset creation property list identifier.
!! \param ndims  Number of dimensions for each chunk.
!! \param dims   Array with dimension sizes for each chunk.
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pset_chunk()
!!
  SUBROUTINE h5pset_chunk_f(prp_id, ndims, dims, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, INTENT(IN) :: ndims
    INTEGER(HSIZE_T), DIMENSION(ndims), INTENT(IN) :: dims
    INTEGER, INTENT(OUT) :: hdferr
    ! C orders the dimensions the opposite way
    INTEGER(HSIZE_T), DIMENSION(1:ndims) :: c_dims

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_chunk(prp_id, ndims, dims) BIND(C, NAME='H5Pset_chunk')
         IMPORT :: C_INT, HID_T, HSIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         INTEGER(C_INT), VALUE :: ndims
         INTEGER(HSIZE_T), DIMENSION(*) :: dims
       END FUNCTION H5Pset_chunk
    END INTERFACE

    c_dims(1:ndims) = dims(ndims:1:-1)

    hdferr = INT(H5Pset_chunk(prp_id, INT(ndims, C_INT), c_dims))

  END SUBROUTINE h5pset_chunk_f

!>
!! \ingroup FH5P
!!
!! \brief Retrieves the size of chunks for the raw data of a chunked layout dataset
!!
!! \param prp_id Property list identifier.
!! \param ndims  Size of dims array.
!! \param dims   Array with dimension sizes for each chunk.
!! \param hdferr Returns number of chunk dimensions if successful and -1 if fails.
!!
!! See C API: @ref H5Pget_chunk()
!!
  SUBROUTINE h5pget_chunk_f(prp_id, ndims, dims, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, INTENT(IN) :: ndims
    INTEGER(HSIZE_T), DIMENSION(ndims), INTENT(OUT) :: dims
    INTEGER, INTENT(OUT) :: hdferr
    INTEGER(HSIZE_T), DIMENSION(1:ndims) :: c_dims

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_chunk(prp_id, max_ndims, dims) BIND(C, NAME='H5Pget_chunk')
         IMPORT :: C_INT, HID_T, HSIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         INTEGER(C_INT), VALUE :: max_ndims
         INTEGER(HSIZE_T), DIMENSION(*) :: dims
       END FUNCTION H5Pget_chunk
    END INTERFACE

    ! On success the C function returns the chunk rank, which is passed back in hdferr
    hdferr = INT(H5Pget_chunk(prp_id, INT(ndims, C_INT), c_dims))
    IF(hdferr .LT. 0) RETURN

    ! C orders the dimensions the opposite way
    dims(1:ndims) = c_dims(ndims:1:-1)

  END SUBROUTINE h5pget_chunk_f

!>
!! \ingroup FH5P
!!
!! \brief Sets compression method and compression level.
!!
!! \param prp_id Property list identifier.
!! \param level  Compression level.
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pset_deflate()
!!
  SUBROUTINE h5pset_deflate_f(prp_id, level, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, INTENT(IN) :: level
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_deflate(prp_id, level) BIND(C, NAME='H5Pset_deflate')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         INTEGER(C_INT), VALUE :: level
       END FUNCTION H5Pset_deflate
    END INTERFACE

    hdferr = INT(H5Pset_deflate(prp_id, INT(level, C_INT)))

  END SUBROUTINE h5pset_deflate_f

!>
!! \ingroup FH5P
!!
!! \brief Retrieves the version information of various objects for a file creation property list.
!!
!! \param prp_id   File creation property list identifier.
!! \param boot     Super block version number.
!! \param freelist Global freelist version number.
!! \param stab     Symbol table version number.
!! \param shhdr    Shared object header version number.
!! \param hdferr   \fortran_error
!!
!! See C API: @ref H5Pget_version()
!!
  SUBROUTINE h5pget_version_f(prp_id, boot, freelist, stab, shhdr, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, DIMENSION(*), INTENT(OUT) :: boot
    INTEGER, DIMENSION(*), INTENT(OUT) :: freelist
    INTEGER, DIMENSION(*), INTENT(OUT) :: stab
    INTEGER, DIMENSION(*), INTENT(OUT) :: shhdr
    INTEGER, INTENT(OUT) :: hdferr
#ifdef H5_NO_DEPRECATED_SYMBOLS
    boot(1)     = 0
    freelist(1) = 0
    stab(1)     = 0
    shhdr(1)    = 0
    hdferr = 0
#else
    INTEGER(C_INT) :: c_boot, c_freelist, c_stab, c_shhdr

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_version(prp_id, boot, freelist, stab, shhdr) &
            BIND(C, NAME='H5Pget_version')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         INTEGER(C_INT) :: boot
         INTEGER(C_INT) :: freelist
         INTEGER(C_INT) :: stab
         INTEGER(C_INT) :: shhdr
       END FUNCTION H5Pget_version
    END INTERFACE

    hdferr = INT(H5Pget_version(prp_id, c_boot, c_freelist, c_stab, c_shhdr))
    IF(hdferr .LT. 0) RETURN

    boot(1)     = INT(c_boot)
    freelist(1) = INT(c_freelist)
    stab(1)     = INT(c_stab)
    shhdr(1)    = INT(c_shhdr)
#endif

  END SUBROUTINE h5pget_version_f

!>
!! \ingroup FH5P
!!
!! \brief Sets user block size.
!!
!! \param prp_id File creation property list to modify.
!! \param size   Size of the user-block in bytes.
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pset_userblock()
!!
  SUBROUTINE h5pset_userblock_f(prp_id, size, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER(HSIZE_T), INTENT(IN) :: size
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER FUNCTION H5Pset_userblock(prp_id, size) &
            BIND(C,NAME='H5Pset_userblock')
         IMPORT :: HID_T, HSIZE_T
         IMPLICIT NONE
         INTEGER(HID_T)  , VALUE :: prp_id
         INTEGER(HSIZE_T), VALUE :: size
       END FUNCTION H5Pset_userblock
    END INTERFACE

    hdferr = H5Pset_userblock(prp_id, size)

  END SUBROUTINE h5pset_userblock_f

!>
!! \ingroup FH5P
!!
!! \brief Gets user block size.
!!
!! \param prp_id     File creation property list identifier.
!! \param block_size Size of the user block in bytes.
!! \param hdferr     \fortran_error
!!
!! See C API: @ref H5Pget_userblock()
!!
  SUBROUTINE h5pget_userblock_f(prp_id, block_size, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER(HSIZE_T), INTENT(OUT) ::  block_size
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER FUNCTION H5Pget_userblock(prp_id, block_size) &
            BIND(C,NAME='H5Pget_userblock')
         IMPORT :: HID_T, HSIZE_T
         IMPLICIT NONE
         INTEGER(HID_T)  , VALUE :: prp_id
         INTEGER(HSIZE_T)        :: block_size
       END FUNCTION H5Pget_userblock
    END INTERFACE

    hdferr = H5Pget_userblock(prp_id,  block_size)

  END SUBROUTINE h5pget_userblock_f

!>
!! \ingroup FH5P
!!
!! \brief Sets the selection I/O mode
!!
!! \param plist_id          \fortran_plist_id
!! \param selection_io_mode The selection I/O mode
!! \param hdferr            \fortran_error
!!
!! See C API: @ref H5Pset_selection_io()
!!
  SUBROUTINE h5pset_selection_io_f(plist_id, selection_io_mode, hdferr)

    IMPLICIT NONE

    INTEGER(HID_T), INTENT(IN) :: plist_id
    INTEGER, INTENT(IN)        :: selection_io_mode
    INTEGER, INTENT(OUT)       :: hdferr

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_selection_io(plist_id, selection_io_mode) BIND(C, NAME='H5Pset_selection_io')
         IMPORT :: HID_T, C_INT
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: plist_id
         INTEGER(C_INT), VALUE :: selection_io_mode
       END FUNCTION H5Pset_selection_io
    END INTERFACE

    hdferr = INT(H5Pset_selection_io(plist_id, INT(selection_io_mode, C_INT)))

  END SUBROUTINE h5pset_selection_io_f

!>
!! \ingroup FH5P
!!
!! \brief Retrieves the selection I/O mode
!!
!! \param plist_id          \fortran_plist_id
!! \param selection_io_mode The selection I/O mode
!! \param hdferr            \fortran_error
!!
!! See C API: @ref H5Pget_selection_io()
!!
  SUBROUTINE h5pget_selection_io_f(plist_id, selection_io_mode, hdferr)

    IMPLICIT NONE

    INTEGER(HID_T), INTENT(IN) :: plist_id
    INTEGER, INTENT(OUT)       :: selection_io_mode
    INTEGER, INTENT(OUT)       :: hdferr

    INTEGER(C_INT) :: c_selection_io_mode

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_selection_io(plist_id, selection_io_mode) BIND(C, NAME='H5Pget_selection_io')
         IMPORT :: HID_T, C_INT
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: plist_id
         INTEGER(C_INT)        :: selection_io_mode
       END FUNCTION H5Pget_selection_io
    END INTERFACE

    hdferr = INT(H5Pget_selection_io(plist_id, c_selection_io_mode))
    selection_io_mode = INT(c_selection_io_mode)

  END SUBROUTINE h5pget_selection_io_f

!>
!! \ingroup FH5P
!!
!! \brief Allows the library to modify the contents of the write buffer
!!
!! \param plist_id         \fortran_plist_id
!! \param modify_write_buf Whether the library can modify the contents of the write buffer
!! \param hdferr           \fortran_error
!!
!! See C API: @ref  H5Pset_modify_write_buf()
!!
  SUBROUTINE h5pset_modify_write_buf_f(plist_id, modify_write_buf, hdferr)

    IMPLICIT NONE

    INTEGER(HID_T), INTENT(IN) :: plist_id
    LOGICAL, INTENT(IN)        :: modify_write_buf
    INTEGER, INTENT(OUT)       :: hdferr

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_modify_write_buf(plist_id, modify_write_buf) BIND(C, NAME='H5Pset_modify_write_buf')
         IMPORT :: HID_T, C_INT, C_BOOL
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: plist_id
         LOGICAL(C_BOOL), VALUE :: modify_write_buf
       END FUNCTION H5Pset_modify_write_buf
    END INTERFACE

    hdferr = INT(H5Pset_modify_write_buf(plist_id, HD5c_bool(modify_write_buf)))

  END SUBROUTINE h5pset_modify_write_buf_f

!>
!! \ingroup FH5P
!!
!! \brief Retrieves the "modify write buffer" property
!!
!! \param plist_id         \fortran_plist_id
!! \param modify_write_buf Whether the library can modify the contents of the write buffer
!! \param hdferr           \fortran_error
!!
!! See C API: @ref  H5Pget_modify_write_buf()
!!
  SUBROUTINE h5pget_modify_write_buf_f(plist_id, modify_write_buf, hdferr)

    IMPLICIT NONE

    INTEGER(HID_T), INTENT(IN) :: plist_id
    LOGICAL, INTENT(OUT)       :: modify_write_buf
    INTEGER, INTENT(OUT)       :: hdferr

    LOGICAL(C_BOOL) :: c_modify_write_buf

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_modify_write_buf(plist_id, modify_write_buf) BIND(C, NAME='H5Pget_modify_write_buf')
         IMPORT :: HID_T, C_INT, C_BOOL
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: plist_id
         LOGICAL(C_BOOL) :: modify_write_buf
       END FUNCTION H5Pget_modify_write_buf
    END INTERFACE

    hdferr = INT(H5Pget_modify_write_buf(plist_id, c_modify_write_buf))
    modify_write_buf = LOGICAL(c_modify_write_buf)

  END SUBROUTINE h5pget_modify_write_buf_f

!>
!! \ingroup FH5P
!!
!! \brief Sets the byte size of the offsets and lengths used to address objects in an HDF5 file.
!!
!! \param prp_id      File creation property list identifier.
!! \param sizeof_addr Size of an object offset in bytes.
!! \param sizeof_size Size of an object length in bytes.
!! \param hdferr      \fortran_error
!!
!! See C API: @ref H5Pset_sizes()
!!
  SUBROUTINE h5pset_sizes_f(prp_id, sizeof_addr, sizeof_size, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER(SIZE_T), INTENT(IN) :: sizeof_addr
    INTEGER(SIZE_T), INTENT(IN) :: sizeof_size
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_sizes(prp_id, sizeof_addr, sizeof_size) BIND(C, NAME='H5Pset_sizes')
         IMPORT :: C_INT, HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         INTEGER(SIZE_T), VALUE :: sizeof_addr
         INTEGER(SIZE_T), VALUE :: sizeof_size
       END FUNCTION H5Pset_sizes
    END INTERFACE

    hdferr = INT(H5Pset_sizes(prp_id, sizeof_addr, sizeof_size))

  END SUBROUTINE h5pset_sizes_f

!>
!! \ingroup FH5P
!!
!! \brief Retrieves the size of the offsets and lengths used in an HDF5 file
!!
!! \param prp_id File Creation property list identifier.
!! \param sizeof_addr Size of an object offset in bytes.
!! \param sizeof_size Size of an object length in bytes.
!! \param hdferr      \fortran_error
!!
!! See C API: @ref H5Pget_sizes()
!!
  SUBROUTINE h5pget_sizes_f(prp_id, sizeof_addr, sizeof_size, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER(SIZE_T), INTENT(OUT) :: sizeof_addr
    INTEGER(SIZE_T), INTENT(OUT) :: sizeof_size
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_sizes(prp_id, sizeof_addr, sizeof_size) BIND(C, NAME='H5Pget_sizes')
         IMPORT :: C_INT, HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         INTEGER(SIZE_T) :: sizeof_addr
         INTEGER(SIZE_T) :: sizeof_size
       END FUNCTION H5Pget_sizes
    END INTERFACE

    hdferr = INT(H5Pget_sizes(prp_id, sizeof_addr, sizeof_size))

  END SUBROUTINE h5pget_sizes_f

!>
!! \ingroup FH5P
!!
!! \brief Sets the size of parameters used to control the symbol table nodes.
!!
!! \param prp_id  File creation property list identifier.
!! \param ik      Symbol table tree rank.
!! \param lk      Symbol table node size.
!! \param hdferr  \fortran_error
!!
!! See C API: @ref H5Pset_sym_k()
!!
  SUBROUTINE h5pset_sym_k_f(prp_id, ik, lk, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, INTENT(IN) :: ik
    INTEGER, INTENT(IN) :: lk
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_sym_k(prp_id, ik, lk) BIND(C, NAME='H5Pset_sym_k')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         INTEGER(C_INT), VALUE :: ik
         INTEGER(C_INT), VALUE :: lk
       END FUNCTION H5Pset_sym_k
    END INTERFACE

    hdferr = INT(H5Pset_sym_k(prp_id, INT(ik, C_INT), INT(lk, C_INT)))

  END SUBROUTINE h5pset_sym_k_f
!>
!! \ingroup FH5P
!!
!! \brief Retrieves the size of the symbol table B-tree 1/2 rank and the symbol table leaf node 1/2 size.
!!
!! \param prp_id File creation property list identifier.
!! \param ik     Symbol table tree 1/2 rank.
!! \param lk     Symbol table node 1/2 size.
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pget_sym_k()
!!
  SUBROUTINE h5pget_sym_k_f(prp_id, ik, lk, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, INTENT(OUT) :: ik
    INTEGER, INTENT(OUT) :: lk
    INTEGER, INTENT(OUT) :: hdferr
    INTEGER(C_INT) :: c_ik
    INTEGER(C_INT) :: c_lk

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_sym_k(prp_id, ik, lk) BIND(C, NAME='H5Pget_sym_k')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         INTEGER(C_INT) :: ik
         INTEGER(C_INT) :: lk
       END FUNCTION H5Pget_sym_k
    END INTERFACE

    hdferr = INT(H5Pget_sym_k(prp_id, c_ik, c_lk))
    IF(hdferr .LT. 0) RETURN

    ik = INT(c_ik)
    lk = INT(c_lk)

  END SUBROUTINE h5pget_sym_k_f
!>
!! \ingroup FH5P
!!
!! \brief Sets the size of the parameter used to control the B-trees for indexing chunked datasets
!!
!! \param  prp_id File creation property list identifier
!! \param ik      1/2 rank of chunked storage B-tree
!! \param hdferr  \fortran_error
!!
!! See C API: @ref H5Pset_istore_k()
!!
  SUBROUTINE h5pset_istore_k_f(prp_id, ik, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, INTENT(IN) :: ik
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_istore_k(prp_id, ik) BIND(C, NAME='H5Pset_istore_k')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         INTEGER(C_INT), VALUE :: ik
       END FUNCTION H5Pset_istore_k
    END INTERFACE

    hdferr = INT(H5Pset_istore_k(prp_id, INT(ik, C_INT)))

  END SUBROUTINE h5pset_istore_k_f

!>
!! \ingroup FH5P
!!
!! \brief Queries the 1/2 rank of an indexed storage B-tree.
!!
!! \param prp_id File creation property list identifier.
!! \param ik     Rank of chunked storage B-tree.
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pget_istore_k()
!!
  SUBROUTINE h5pget_istore_k_f(prp_id, ik, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, INTENT(OUT) :: ik
    INTEGER, INTENT(OUT) :: hdferr
    INTEGER(C_INT) :: c_ik

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_istore_k(prp_id, ik) BIND(C, NAME='H5Pget_istore_k')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         INTEGER(C_INT) :: ik
       END FUNCTION H5Pget_istore_k
    END INTERFACE

    hdferr = INT(H5Pget_istore_k(prp_id, c_ik))
    IF(hdferr .LT. 0) RETURN

    ik = INT(c_ik)

  END SUBROUTINE h5pget_istore_k_f

!>
!! \ingroup FH5P
!!
!! \brief Returns low-lever driver identifier.
!!
!! \param prp_id File access or data transfer property list identifier.
!! \param driver Low-level driver identifier.
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pget_driver()
!!
  SUBROUTINE h5pget_driver_f(prp_id, driver, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER(HID_T), INTENT(OUT) :: driver
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(HID_T) FUNCTION H5Pget_driver(prp_id) BIND(C, NAME='H5Pget_driver')
         IMPORT :: HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
       END FUNCTION H5Pget_driver
    END INTERFACE

    driver = H5Pget_driver(prp_id)

    hdferr = 0
    IF(driver .LT. 0) hdferr = -1

  END SUBROUTINE h5pget_driver_f

!>
!! \ingroup FH5P
!!
!! \brief Sets the standard I/O driver.
!!
!! \param prp_id File access property list identifier.
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pset_fapl_stdio()
!!
  SUBROUTINE h5pset_fapl_stdio_f(prp_id, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_fapl_stdio(prp_id) BIND(C, NAME='H5Pset_fapl_stdio')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
       END FUNCTION H5Pset_fapl_stdio
    END INTERFACE

    hdferr = INT(H5Pset_fapl_stdio(prp_id))

  END SUBROUTINE h5pset_fapl_stdio_f

!>
!! \ingroup FH5P
!!
!! \brief Sets the sec2 driver.
!!
!! \param prp_id File access property list identifier.
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pset_fapl_sec2()
!!
  SUBROUTINE h5pset_fapl_sec2_f(prp_id, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_fapl_sec2(prp_id) BIND(C, NAME='H5Pset_fapl_sec2')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
       END FUNCTION H5Pset_fapl_sec2
    END INTERFACE

    hdferr = INT(H5Pset_fapl_sec2(prp_id))

  END SUBROUTINE h5pset_fapl_sec2_f

!>
!! \ingroup FH5P
!!
!! \brief Sets alignment properties of a file access property list.
!!
!! \param prp_id    File access property list identifier.
!! \param threshold Threshold value.
!! \param alignment Alignment value.
!! \param hdferr    \fortran_error
!!
!! See C API: @ref H5Pset_alignment()
!!
  SUBROUTINE h5pset_alignment_f(prp_id, threshold,  alignment, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER(HSIZE_T), INTENT(IN) :: threshold
    INTEGER(HSIZE_T), INTENT(IN) :: alignment
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_alignment(prp_id, threshold, alignment) BIND(C, NAME='H5Pset_alignment')
         IMPORT :: C_INT, HID_T, HSIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         INTEGER(HSIZE_T), VALUE :: threshold
         INTEGER(HSIZE_T), VALUE :: alignment
       END FUNCTION H5Pset_alignment
    END INTERFACE

    hdferr = INT(H5Pset_alignment(prp_id, threshold, alignment))

  END SUBROUTINE h5pset_alignment_f

!>
!! \ingroup FH5P
!!
!! \brief Retrieves the current settings for alignment properties from a file access property list.
!!
!! \param prp_id    File access property list identifier.
!! \param threshold Threshold value.
!! \param alignment Alignment value.
!! \param hdferr    \fortran_error
!!
!! See C API: @ref H5Pget_alignment()
!!
  SUBROUTINE h5pget_alignment_f(prp_id, threshold,  alignment, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER(HSIZE_T), INTENT(OUT) :: threshold
    INTEGER(HSIZE_T), INTENT(OUT) :: alignment
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_alignment(prp_id, threshold, alignment) BIND(C, NAME='H5Pget_alignment')
         IMPORT :: C_INT, HID_T, HSIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         INTEGER(HSIZE_T) :: threshold
         INTEGER(HSIZE_T) :: alignment
       END FUNCTION H5Pget_alignment
    END INTERFACE

    hdferr = INT(H5Pget_alignment(prp_id, threshold, alignment))

  END SUBROUTINE h5pget_alignment_f

!>
!! \ingroup FH5P
!!
!! \brief Modifies the file access property list to use the H5FD_CORE driver.
!!
!! \param prp_id        File access property list identifier.
!! \param increment     Size, in bytes, of memory increments.
!! \param backing_store Boolean flag indicating whether to write the file contents to disk when the file is closed.
!! \param hdferr        \fortran_error
!!
!! See C API: @ref H5Pset_fapl_core()
!!
  SUBROUTINE h5pset_fapl_core_f(prp_id, increment, backing_store, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER(SIZE_T), INTENT(IN) :: increment
    LOGICAL, INTENT(IN) :: backing_store
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_fapl_core(prp_id, increment, backing_store) &
            BIND(C, NAME='H5Pset_fapl_core')
         IMPORT :: C_BOOL, C_INT, HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         INTEGER(SIZE_T), VALUE :: increment
         LOGICAL(C_BOOL), VALUE :: backing_store
       END FUNCTION H5Pset_fapl_core
    END INTERFACE

    hdferr = INT(H5Pset_fapl_core(prp_id, increment, HD5c_bool(backing_store)))

  END SUBROUTINE h5pset_fapl_core_f

!>
!! \ingroup FH5P
!!
!! \brief Queries core file driver properties.
!!
!! \param prp_id        File access property list identifier.
!! \param increment     Size, in bytes, of memory increments.
!! \param backing_store Boolean flag indicating whether to write the file contents to disk when the file is closed.
!! \param hdferr        \fortran_error
!!
!! See C API: @ref H5Pget_fapl_core()
!!
  SUBROUTINE h5pget_fapl_core_f(prp_id, increment, backing_store, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER(SIZE_T), INTENT(OUT) :: increment
    LOGICAL, INTENT(OUT) :: backing_store
    INTEGER, INTENT(OUT) :: hdferr
    LOGICAL(C_BOOL) :: c_backing_store

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_fapl_core(prp_id, increment, backing_store) &
            BIND(C, NAME='H5Pget_fapl_core')
         IMPORT :: C_BOOL, C_INT, HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         INTEGER(SIZE_T) :: increment
         LOGICAL(C_BOOL) :: backing_store
       END FUNCTION H5Pget_fapl_core
    END INTERFACE

    hdferr = INT(H5Pget_fapl_core(prp_id, increment, c_backing_store))
    IF(hdferr .LT. 0) RETURN

    backing_store = LOGICAL(c_backing_store)

  END SUBROUTINE h5pget_fapl_core_f

!>
!! \ingroup FH5P
!!
!! \brief Sets the file access property list to use the family driver.
!!
!! \param prp_id     File access property list identifier.
!! \param memb_size  Size in bytes of each file member.
!! \param memb_plist Identifier of the file access property list to be used for each family member
!! \param hdferr     \fortran_error
!!
!! See C API: @ref H5Pset_fapl_family()
!!
  SUBROUTINE h5pset_fapl_family_f(prp_id, memb_size, memb_plist , hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER(HSIZE_T), INTENT(IN) :: memb_size
    INTEGER(HID_T), INTENT(IN) :: memb_plist
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_fapl_family(prp_id, memb_size, memb_plist) &
            BIND(C, NAME='H5Pset_fapl_family')
         IMPORT :: C_INT, HID_T, HSIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         INTEGER(HSIZE_T), VALUE :: memb_size
         INTEGER(HID_T), VALUE :: memb_plist
       END FUNCTION H5Pset_fapl_family
    END INTERFACE

    hdferr = INT(H5Pset_fapl_family(prp_id, memb_size, memb_plist))

  END SUBROUTINE h5pset_fapl_family_f

!>
!! \ingroup FH5P
!!
!! \brief Returns file access property list information.
!!
!! \param prp_id     File access property list identifier.
!! \param memb_size  Size in bytes of each file member.
!! \param memb_plist Identifier of the file access property list to be used for each family member
!! \param hdferr     \fortran_error
!!
!! See C API: @ref H5Pget_fapl_family()
!!
  SUBROUTINE h5pget_fapl_family_f(prp_id, memb_size, memb_plist , hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER(HSIZE_T), INTENT(OUT) :: memb_size
    INTEGER(HID_T), INTENT(OUT) :: memb_plist
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_fapl_family(prp_id, memb_size, memb_plist) &
            BIND(C, NAME='H5Pget_fapl_family')
         IMPORT :: C_INT, HID_T, HSIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         INTEGER(HSIZE_T) :: memb_size
         INTEGER(HID_T) :: memb_plist
       END FUNCTION H5Pget_fapl_family
    END INTERFACE

    hdferr = INT(H5Pget_fapl_family(prp_id, memb_size, memb_plist))

  END SUBROUTINE h5pget_fapl_family_f

!>
!! \ingroup FH5P
!!
!! \brief Sets the meta data cache and raw data chunk cache parameters
!!
!! \param prp_id      File access property list identifier.
!! \param mdc_nelmts  Number of elements (objects) in the metadata cache.
!! \param rdcc_nelmts Number of elements (objects) in the raw data chunk cache.
!! \param rdcc_nbytes Total size of the raw data chunk cache, in bytes.
!! \param rdcc_w0     Preemption policy (0 or 1).
!! \param hdferr      \fortran_error
!!
!! See C API: @ref H5Pset_cache()
!!
  SUBROUTINE h5pset_cache_f(prp_id, mdc_nelmts,rdcc_nelmts, rdcc_nbytes, rdcc_w0, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, INTENT(IN) :: mdc_nelmts
    INTEGER(SIZE_T), INTENT(IN) :: rdcc_nelmts
    INTEGER(SIZE_T), INTENT(IN) :: rdcc_nbytes
    REAL, INTENT(IN) :: rdcc_w0
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_cache(prp_id, mdc_nelmts, rdcc_nelmts, rdcc_nbytes, rdcc_w0) &
            BIND(C, NAME='H5Pset_cache')
         IMPORT :: C_DOUBLE, C_INT, HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         INTEGER(C_INT), VALUE :: mdc_nelmts
         INTEGER(SIZE_T), VALUE :: rdcc_nelmts
         INTEGER(SIZE_T), VALUE :: rdcc_nbytes
         REAL(C_DOUBLE), VALUE :: rdcc_w0
       END FUNCTION H5Pset_cache
    END INTERFACE

    hdferr = INT(H5Pset_cache(prp_id, INT(mdc_nelmts, C_INT), rdcc_nelmts, rdcc_nbytes, REAL(rdcc_w0, C_DOUBLE)))

  END SUBROUTINE h5pset_cache_f

!>
!! \ingroup FH5P
!!
!! \brief Queries the meta data cache and raw data chunk cache parameters.
!!
!! \param prp_id      File access property list identifier.
!! \param mdc_nelmts  Number of elements (objects) in the metadata cache
!! \param rdcc_nelmts Number of elements (objects) in the raw data chunk cache
!! \param rdcc_nbytes Total size of the raw data chunk cache, in bytes.
!! \param rdcc_w0     Preemption policy (0 or 1).
!! \param hdferr      \fortran_error
!!
!! See C API: @ref H5Pget_cache()
!!
  SUBROUTINE h5pget_cache_f(prp_id, mdc_nelmts, rdcc_nelmts, rdcc_nbytes, rdcc_w0, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, INTENT(OUT) :: mdc_nelmts
    INTEGER(SIZE_T), INTENT(OUT) :: rdcc_nelmts
    INTEGER(SIZE_T), INTENT(OUT) :: rdcc_nbytes
    REAL, INTENT(OUT) :: rdcc_w0
    INTEGER, INTENT(OUT) :: hdferr
    INTEGER(C_INT) :: c_mdc_nelmts
    REAL(C_DOUBLE) :: c_rdcc_w0

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_cache(prp_id, mdc_nelmts, rdcc_nelmts, rdcc_nbytes, rdcc_w0) &
            BIND(C, NAME='H5Pget_cache')
         IMPORT :: C_DOUBLE, C_INT, HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         INTEGER(C_INT) :: mdc_nelmts
         INTEGER(SIZE_T) :: rdcc_nelmts
         INTEGER(SIZE_T) :: rdcc_nbytes
         REAL(C_DOUBLE) :: rdcc_w0
       END FUNCTION H5Pget_cache
    END INTERFACE

    hdferr = INT(H5Pget_cache(prp_id, c_mdc_nelmts, rdcc_nelmts, rdcc_nbytes, c_rdcc_w0))
    IF(hdferr .LT. 0) RETURN

    mdc_nelmts = INT(c_mdc_nelmts)
    rdcc_w0 = REAL(c_rdcc_w0)

  END SUBROUTINE h5pget_cache_f

!>
!! \ingroup FH5P
!!
!! \brief Emulates the old split file driver.
!!
!! \param prp_id     File access property list identifier.
!! \param meta_ext   Name of the extension for the metafile filename.
!! \param meta_plist Identifier of the meta file access property list.
!! \param raw_ext    Name extension for the raw file filename.
!! \param raw_plist  Identifier of the raw file access property list.
!! \param hdferr     \fortran_error
!!
!! See C API: @ref H5Pset_fapl_split()
!!
  SUBROUTINE h5pset_fapl_split_f(prp_id, meta_ext, meta_plist, raw_ext, raw_plist, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    CHARACTER(LEN=*), INTENT(IN) :: meta_ext
    INTEGER(HID_T), INTENT(IN) :: meta_plist
    CHARACTER(LEN=*), INTENT(IN) :: raw_ext
    INTEGER(HID_T), INTENT(IN) :: raw_plist
    INTEGER, INTENT(OUT) :: hdferr
    CHARACTER(LEN=LEN_TRIM(meta_ext)+1,KIND=C_CHAR) :: c_meta_ext
    CHARACTER(LEN=LEN_TRIM(raw_ext)+1,KIND=C_CHAR) :: c_raw_ext

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_fapl_split(prp_id, meta_ext, meta_plist, raw_ext, raw_plist) &
            BIND(C, NAME='H5Pset_fapl_split')
         IMPORT :: C_CHAR, C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: meta_ext
         INTEGER(HID_T), VALUE :: meta_plist
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: raw_ext
         INTEGER(HID_T), VALUE :: raw_plist
       END FUNCTION H5Pset_fapl_split
    END INTERFACE

    c_meta_ext = TRIM(meta_ext)//C_NULL_CHAR
    c_raw_ext  = TRIM(raw_ext)//C_NULL_CHAR

    hdferr = INT(H5Pset_fapl_split(prp_id, c_meta_ext, meta_plist, c_raw_ext, raw_plist))

  END SUBROUTINE h5pset_fapl_split_f

!>
!! \ingroup FH5P
!!
!! \brief Sets garbage collecting references flag.
!!
!! \param prp_id       File access property list identifier.
!! \param gc_reference Flag for setting garbage collection on and off (1 or 0).
!! \param hdferr       \fortran_error
!!
!! See C API: @ref H5Pset_gc_references()
!!
  SUBROUTINE h5pset_gc_references_f(prp_id, gc_reference, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, INTENT(IN) :: gc_reference
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_gc_references(prp_id, gc_reference) BIND(C, NAME='H5Pset_gc_references')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         INTEGER(C_INT), VALUE :: gc_reference
       END FUNCTION H5Pset_gc_references
    END INTERFACE

    hdferr = INT(H5Pset_gc_references(prp_id, INT(gc_reference, C_INT)))

  END SUBROUTINE h5pset_gc_references_f

!>
!! \ingroup FH5P
!!
!! \brief Returns garbage collecting references setting.
!!
!! \param prp_id       File access property list identifier.
!! \param gc_reference Flag for setting garbage collection on and off (1 or 0)
!! \param hdferr       \fortran_error
!!
!! See C API: @ref H5Pget_gc_references()
!!
  SUBROUTINE h5pget_gc_references_f(prp_id, gc_reference, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, INTENT(OUT) :: gc_reference
    INTEGER, INTENT(OUT) :: hdferr
    INTEGER(C_INT) :: c_gc_reference

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_gc_references(prp_id, gc_reference) BIND(C, NAME='H5Pget_gc_references')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         INTEGER(C_INT) :: gc_reference
       END FUNCTION H5Pget_gc_references
    END INTERFACE

    hdferr = INT(H5Pget_gc_references(prp_id, c_gc_reference))
    IF(hdferr .LT. 0) RETURN

    gc_reference = INT(c_gc_reference)

  END SUBROUTINE h5pget_gc_references_f

!>
!! \ingroup FH5P
!!
!! \brief Sets the type of storage used store the raw data
!!       for a dataset.
!!
!! \param prp_id Data creation property list identifier.
!! \param layout Type of storage layout for raw data. Possible values are:
!!               \li H5D_COMPACT_F
!!               \li H5D_CONTIGUOUS_F
!!               \li H5D_CHUNKED_F
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pset_layout()
!!
  SUBROUTINE h5pset_layout_f(prp_id, layout, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, INTENT(IN) :: layout
                                         !   H5D_CHUNKED_F
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_layout(prp_id, layout) BIND(C, NAME='H5Pset_layout')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         INTEGER(C_INT), VALUE :: layout
       END FUNCTION H5Pset_layout
    END INTERFACE

    hdferr = INT(H5Pset_layout(prp_id, INT(layout, C_INT)))

  END SUBROUTINE h5pset_layout_f

!>
!! \ingroup FH5P
!!
!! \brief Returns the layout of the raw data for a dataset.
!!
!! \param prp_id Data creation property list identifier.
!! \param layout Type of storage layout for raw data. Possible values are:
!!               \li H5D_COMPACT_F
!!               \li H5D_CONTIGUOUS_F
!!               \li H5D_CHUNKED_F
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pget_layout()
!!
  SUBROUTINE h5pget_layout_f(prp_id, layout, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, INTENT(OUT) :: layout
                                         !  H5D_CHUNKED_F(2)
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_layout(prp_id) BIND(C, NAME='H5Pget_layout')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
       END FUNCTION H5Pget_layout
    END INTERFACE

    layout = INT(H5Pget_layout(prp_id))

    hdferr = 0
    IF(layout .LT. 0) hdferr = -1

  END SUBROUTINE h5pget_layout_f

!>
!! \ingroup FH5P
!!
!! \brief Adds a filter to the filter pipeline.
!!
!! \param prp_id    Data creation or transfer property list identifier.
!! \param filter    Filter to be added to the pipeline.
!! \param flags     Bit vector specifying certain general properties of the filter.
!! \param cd_nelmts Number of elements in cd_values.
!! \param cd_values Auxiliary data for the filter.
!! \param hdferr    \fortran_error
!!
!! See C API: @ref H5Pset_filter()
!!
  SUBROUTINE h5pset_filter_f(prp_id, filter, flags, cd_nelmts, cd_values,  hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, INTENT(IN) :: filter
    INTEGER, INTENT(IN) :: flags
    INTEGER(SIZE_T), INTENT(IN) :: cd_nelmts
    INTEGER, DIMENSION(*), INTENT(IN) :: cd_values
    INTEGER, INTENT(OUT) :: hdferr
    ! Filter parameters are unsigned integers in C
    INTEGER(C_INT), DIMENSION(:), ALLOCATABLE :: c_cd_values
    INTEGER(SIZE_T) :: i

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_filter(prp_id, filter, flags, cd_nelmts, cd_values) &
            BIND(C, NAME='H5Pset_filter')
         IMPORT :: C_INT, HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         INTEGER(C_INT), VALUE :: filter
         INTEGER(C_INT), VALUE :: flags
         INTEGER(SIZE_T), VALUE :: cd_nelmts
         INTEGER(C_INT), DIMENSION(*) :: cd_values
       END FUNCTION H5Pset_filter
    END INTERFACE

    ALLOCATE(c_cd_values(1:MAX(cd_nelmts, 1_SIZE_T)), STAT=hdferr)
    IF (hdferr .NE. 0) THEN
       hdferr = -1
       RETURN
    ENDIF
    DO i = 1, cd_nelmts
       c_cd_values(i) = INT(cd_values(i), C_INT)
    ENDDO

    hdferr = INT(H5Pset_filter(prp_id, INT(filter, C_INT), INT(flags, C_INT), cd_nelmts, c_cd_values))

    DEALLOCATE(c_cd_values)

  END SUBROUTINE h5pset_filter_f

!>
!! \ingroup FH5P
!!
!! \brief Returns the number of filters in the pipeline.
!!
!! \param prp_id   Data creation or transfer property list identifier.
!! \param nfilters Number of filters in the pipeline.
!! \param hdferr   \fortran_error
!!
  SUBROUTINE h5pget_nfilters_f(prp_id, nfilters, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, INTENT(OUT) :: nfilters
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_nfilters(prp_id) BIND(C, NAME='H5Pget_nfilters')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
       END FUNCTION H5Pget_nfilters
    END INTERFACE

    nfilters = INT(H5Pget_nfilters(prp_id))

    hdferr = 0
    IF(nfilters .LT. 0) hdferr = -1

  END SUBROUTINE h5pget_nfilters_f

!>
!! \ingroup FH5P
!!
!! \brief Returns information about a filter in a pipeline
!!
!! \param prp_id        Data creation or transfer property list identifier
!! \param filter_number Sequence number within the filter pipeline of the filter for which information is sought
!! \param filter_id     Filter identification number.
!! \param flags         Bitbit vector specifying certain general properties of the filter.
!! \param cd_nelmts     Number of elements in cd_values.
!! \param cd_values     Auxiliary data for the filter.
!! \param namelen       Number of characters in the name buffer.
!! \param name          Buffer to retrieve filter name.
!! \param hdferr        \fortran_error
!!
!! See C API: @ref H5Pget_filter2()
!!
  SUBROUTINE h5pget_filter_f(prp_id, filter_number, flags, cd_nelmts, cd_values, namelen, name, filter_id, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, INTENT(IN) :: filter_number
    INTEGER, DIMENSION(*), INTENT(OUT) :: cd_values
    INTEGER, INTENT(OUT) :: flags
    INTEGER(SIZE_T), INTENT(INOUT) :: cd_nelmts
    INTEGER(SIZE_T), INTENT(IN) :: namelen
    CHARACTER(LEN=*), INTENT(OUT) :: name
    INTEGER, INTENT(OUT) :: filter_id
    INTEGER, INTENT(OUT) :: hdferr
    CHARACTER(LEN=1,KIND=C_CHAR), DIMENSION(1:namelen+1) :: c_name
    INTEGER(C_INT), DIMENSION(:), ALLOCATABLE :: c_cd_values
    INTEGER(C_INT) :: c_flags
    INTEGER(C_INT) :: c_filter
    INTEGER(SIZE_T) :: cd_nelmts_in, i

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_filter2(prp_id, idx, flags, cd_nelmts, cd_values, namelen, name, filter_config) &
            BIND(C, NAME='H5Pget_filter2')
         IMPORT :: C_CHAR, C_INT, C_PTR, HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         INTEGER(C_INT), VALUE :: idx
         INTEGER(C_INT) :: flags
         INTEGER(SIZE_T) :: cd_nelmts
         INTEGER(C_INT), DIMENSION(*) :: cd_values
         INTEGER(SIZE_T), VALUE :: namelen
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: name
         TYPE(C_PTR), VALUE :: filter_config
       END FUNCTION H5Pget_filter2
    END INTERFACE

    cd_nelmts_in = cd_nelmts
    ALLOCATE(c_cd_values(1:MAX(cd_nelmts_in, 1_SIZE_T)), STAT=hdferr)
    IF (hdferr .NE. 0) THEN
       hdferr = -1
       RETURN
    ENDIF
    c_name(1) = C_NULL_CHAR

    c_filter = H5Pget_filter2(prp_id, INT(filter_number, C_INT), c_flags, cd_nelmts, c_cd_values, &
         namelen + 1_SIZE_T, c_name, C_NULL_PTR)
    IF(c_filter .LT. 0_C_INT)THEN
       DEALLOCATE(c_cd_values)
       hdferr = -1
       RETURN
    ENDIF
    filter_id = INT(c_filter)
    flags = INT(c_flags)

    ! C reports how many values the filter has, which may exceed the room given
    DO i = 1, MIN(cd_nelmts, cd_nelmts_in)
       cd_values(i) = INT(c_cd_values(i))
    ENDDO
    DEALLOCATE(c_cd_values)

    name = ' '
    DO i = 1, MIN(namelen, INT(LEN(name), SIZE_T))
       IF(c_name(i) .EQ. C_NULL_CHAR) EXIT
       name(i:i) = c_name(i)
    ENDDO

    hdferr = 0

  END SUBROUTINE h5pget_filter_f

!>
!! \ingroup FH5P
!!
!! \brief Adds an external file to the list of external files.
!!
!! \param prp_id Dataset creation property list identifier.
!! \param name   Name of external file.
!! \param offset Offset in bytes from the beginning of the file to the location in the file where the data starts.
!! \param bytes  Size of the external file data.
!! \param hdferr \fortran_error
!!
!! \note On Windows, off_t is typically a 32-bit signed long value, which
!!       limits the valid offset that can be set to 2 GiB.
!!
!! See C API: @ref H5Pset_external()
!!
  SUBROUTINE h5pset_external_f(prp_id, name, offset, bytes, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    CHARACTER(LEN=*), INTENT(IN) :: name
    INTEGER(OFF_T), INTENT(IN) :: offset
    INTEGER(HSIZE_T), INTENT(IN) :: bytes
    INTEGER, INTENT(OUT) :: hdferr
    INTEGER :: namelen

    INTERFACE
       INTEGER FUNCTION h5pset_external_c(prp_id, name,namelen, offset, bytes) &
            BIND(C,NAME='h5pset_external_c')
         IMPORT :: C_CHAR
         IMPORT :: HID_T, OFF_T, HSIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), INTENT(IN) :: prp_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*), INTENT(IN) :: name
         INTEGER :: namelen
         INTEGER(OFF_T), INTENT(IN) :: offset
         INTEGER(HSIZE_T), INTENT(IN) :: bytes
       END FUNCTION h5pset_external_c
    END INTERFACE

    namelen = LEN(name)
    hdferr = h5pset_external_c(prp_id, name, namelen, offset, bytes)
  END SUBROUTINE h5pset_external_f

!>
!! \ingroup FH5P
!!
!! \brief Returns the number of external files for a dataset.
!!
!! \param prp_id Dataset creation property list identifier.
!! \param count  Number of external files for the specified dataset.
!! \param hdferr \fortran_error
!!
!! See C API: int H5Pget_external_count(hid_t plist_id);
!!
  SUBROUTINE h5pget_external_count_f(prp_id, count, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, INTENT(OUT) :: count
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_external_count(prp_id) BIND(C, NAME='H5Pget_external_count')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
       END FUNCTION H5Pget_external_count
    END INTERFACE

    count = INT(H5Pget_external_count(prp_id))

    hdferr = 0
    IF(count .LT. 0) hdferr = -1

  END SUBROUTINE h5pget_external_count_f

!>
!! \ingroup FH5P
!!
!! \brief Returns information about an external file.
!!
!! \param prp_id    Dataset creation property list identifier.
!! \param idx       External file index.
!! \param name_size Maximum size of name array.
!! \param name      Name of the external file.
!! \param offset    Offset in bytes from the beginning of the file to the location in the file where the data starts.
!! \param bytes     Size of the external file data.
!! \param hdferr    \fortran_error
!!
!! \note On Windows, off_t is typically a 32-bit signed long value, which
!!       limits the valid offset that can be returned to 2 GiB.
!!
!! See C API: @ref H5Pget_external()
!!
  SUBROUTINE h5pget_external_f(prp_id, idx, name_size, name, offset, bytes, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, INTENT(IN) :: idx
    INTEGER(SIZE_T), INTENT(IN) :: name_size
    CHARACTER(LEN=*), INTENT(OUT) :: name
    INTEGER(OFF_T), INTENT(OUT) :: offset
    INTEGER(HSIZE_T), INTENT(OUT) :: bytes
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER FUNCTION h5pget_external_c(prp_id, idx, name_size, name, offset, bytes) &
            BIND(C,NAME='h5pget_external_c')
         IMPORT :: C_CHAR
         IMPORT :: HID_T, SIZE_T, HSIZE_T, OFF_T
         IMPLICIT NONE
         INTEGER(HID_T), INTENT(IN) :: prp_id
         INTEGER, INTENT(IN) :: idx
         INTEGER(SIZE_T), INTENT(IN) :: name_size
         CHARACTER(KIND=C_CHAR), DIMENSION(*), INTENT(OUT) :: name
         INTEGER(OFF_T), INTENT(OUT) :: offset
         INTEGER(HSIZE_T), INTENT(OUT) :: bytes
       END FUNCTION h5pget_external_c
    END INTERFACE

    hdferr = h5pget_external_c(prp_id, idx, name_size, name, offset, bytes)
  END SUBROUTINE h5pget_external_f

!>
!! \ingroup FH5P
!!
!! \brief Sets B-tree split ratios for a dataset transfer property list.
!!
!! \param prp_id The dataset transfer property list identifier.
!! \param left   The B-tree split ratio for left-most nodes.
!! \param middle The B-tree split ratio for all other nodes.
!! \param right  The B-tree split ratio for right-most nodes.
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pset_btree_ratios()
!!
  SUBROUTINE h5pset_btree_ratios_f(prp_id, left, middle, right, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    REAL, INTENT(IN) :: left
    REAL, INTENT(IN) :: middle
    REAL, INTENT(IN) :: right
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_btree_ratios(prp_id, left, middle, right) &
            BIND(C, NAME='H5Pset_btree_ratios')
         IMPORT :: C_DOUBLE, C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         REAL(C_DOUBLE), VALUE :: left
         REAL(C_DOUBLE), VALUE :: middle
         REAL(C_DOUBLE), VALUE :: right
       END FUNCTION H5Pset_btree_ratios
    END INTERFACE

    hdferr = INT(H5Pset_btree_ratios(prp_id, REAL(left, C_DOUBLE), REAL(middle, C_DOUBLE), REAL(right, C_DOUBLE)))

  END SUBROUTINE h5pset_btree_ratios_f

!>
!! \ingroup FH5P
!!
!! \brief Gets B-tree split ratios for a dataset transfer property list
!!
!! \param prp_id The dataset transfer property list identifier.
!! \param left   The B-tree split ratio for left-most nodes.
!! \param middle The B-tree split ratio for all other nodes.
!! \param right  The B-tree split ratio for right-most nodes.
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pget_btree_ratios()
!!
  SUBROUTINE h5pget_btree_ratios_f(prp_id, left, middle, right, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    REAL, INTENT(OUT) :: left
    REAL, INTENT(OUT) :: middle
    REAL, INTENT(OUT) :: right
    INTEGER, INTENT(OUT) :: hdferr
    REAL(C_DOUBLE) :: c_left
    REAL(C_DOUBLE) :: c_middle
    REAL(C_DOUBLE) :: c_right

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_btree_ratios(prp_id, left, middle, right) &
            BIND(C, NAME='H5Pget_btree_ratios')
         IMPORT :: C_DOUBLE, C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         REAL(C_DOUBLE) :: left
         REAL(C_DOUBLE) :: middle
         REAL(C_DOUBLE) :: right
       END FUNCTION H5Pget_btree_ratios
    END INTERFACE

    hdferr = INT(H5Pget_btree_ratios(prp_id, c_left, c_middle, c_right))
    IF(hdferr .LT. 0) RETURN

    left = REAL(c_left)
    middle = REAL(c_middle)
    right = REAL(c_right)

  END SUBROUTINE h5pget_btree_ratios_f

!>
!! \ingroup FH5P
!!
!! \brief Returns the degree for the file close behavior.
!!
!! \param fapl_id File access property list identifier.
!! \param degree  Possible values are:
!!                \li H5F_CLOSE_DEFAULT_F
!!                \li H5F_CLOSE_WEAK_F
!!                \li H5F_CLOSE_SEMI_F
!!                \li H5F_CLOSE_STRONG_F
!! \param hdferr  \fortran_error
!!
!! See C API: @ref H5Pget_fclose_degree()
!!
  SUBROUTINE h5pget_fclose_degree_f(fapl_id, degree, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: fapl_id
    INTEGER, INTENT(OUT) :: degree
                                !  H5F_CLOSE_STRONG_F
    INTEGER, INTENT(OUT) :: hdferr
    INTEGER(C_INT) :: c_degree

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_fclose_degree(fapl_id, degree) BIND(C, NAME='H5Pget_fclose_degree')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: fapl_id
         INTEGER(C_INT) :: degree
       END FUNCTION H5Pget_fclose_degree
    END INTERFACE

    hdferr = INT(H5Pget_fclose_degree(fapl_id, c_degree))
    IF(hdferr .LT. 0) RETURN

    degree = INT(c_degree)

  END SUBROUTINE h5pget_fclose_degree_f

!>
!! \ingroup FH5P
!!
!! \brief Sets the degree for the file close behavior.
!!
!! \param fapl_id File access property list identifier.
!! \param degree  Possible values are:
!!                \li H5F_CLOSE_DEFAULT_F
!!                \li H5F_CLOSE_WEAK_F
!!                \li H5F_CLOSE_SEMI_F
!!                \li H5F_CLOSE_STRONG_F
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pset_fclose_degree()
!!
  SUBROUTINE h5pset_fclose_degree_f(fapl_id, degree, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: fapl_id
    INTEGER, INTENT(IN) :: degree
                                !  H5F_CLOSE_STRONG_F
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_fclose_degree(fapl_id, degree) BIND(C, NAME='H5Pset_fclose_degree')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: fapl_id
         INTEGER(C_INT), VALUE :: degree
       END FUNCTION H5Pset_fclose_degree
    END INTERFACE

    hdferr = INT(H5Pset_fclose_degree(fapl_id, INT(degree, C_INT)))

  END SUBROUTINE h5pset_fclose_degree_f

!>
!! \ingroup FH5P
!!
!! \brief Checks if two property lists are equal
!!
!! \param plist1_id Property list identifier.
!! \param plist2_id Property list identifier.
!! \param flag      Flag, Possible values: .TRUE. or .FALSE.
!! \param hdferr:   \fortran_error and flag is set to .FALSE.
!!
!! See C API: @ref H5Pequal()
!!
  SUBROUTINE h5pequal_f(plist1_id, plist2_id, flag, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: plist1_id
    INTEGER(HID_T), INTENT(IN) :: plist2_id
    LOGICAL, INTENT(OUT)       :: flag
    INTEGER, INTENT(OUT)       :: hdferr
    INTEGER(C_INT) :: c_status

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pequal(plist1_id, plist2_id) BIND(C, NAME='H5Pequal')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: plist1_id
         INTEGER(HID_T), VALUE :: plist2_id
       END FUNCTION H5Pequal
    END INTERFACE

    c_status = H5Pequal(plist1_id, plist2_id)

    flag = c_status .GT. 0_C_INT
    hdferr = 0
    IF(c_status .LT. 0_C_INT) hdferr = -1

  END SUBROUTINE h5pequal_f

!>
!! \ingroup FH5P
!!
!! \brief Sets sixe for conversion buffer
!!
!! \param plist_id Data transfer property list identifier.
!! \param size     Buffer size.
!! \param hdferr   \fortran_error
!!
!! See C API: @ref H5Pset_buffer()
!!
  SUBROUTINE h5pset_buffer_f(plist_id, size, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: plist_id
    INTEGER(HSIZE_T), INTENT(IN) :: size
    INTEGER, INTENT(OUT)       :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_buffer(plist_id, size, tconv, bkg) BIND(C, NAME='H5Pset_buffer')
         IMPORT :: C_INT, C_PTR, HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: plist_id
         INTEGER(SIZE_T), VALUE :: size
         TYPE(C_PTR), VALUE :: tconv
         TYPE(C_PTR), VALUE :: bkg
       END FUNCTION H5Pset_buffer
    END INTERFACE

    hdferr = INT(H5Pset_buffer(plist_id, INT(size, SIZE_T), C_NULL_PTR, C_NULL_PTR))

  END SUBROUTINE h5pset_buffer_f

!>
!! \ingroup FH5P
!!
!! \brief Gets size for conversion buffer
!!
!! \param plist_id Data transfer property list identifier.
!! \param size     Buffer size.
!! \param hdferr   \fortran_error
!!
!! See C API: @ref H5Pget_buffer()
!!
  SUBROUTINE h5pget_buffer_f(plist_id, size, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: plist_id
    INTEGER(HSIZE_T), INTENT(OUT) :: size
    INTEGER, INTENT(OUT)       :: hdferr
    INTERFACE
       INTEGER(SIZE_T) FUNCTION H5Pget_buffer(plist_id, tconv, bkg) BIND(C, NAME='H5Pget_buffer')
         IMPORT :: C_PTR, HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: plist_id
         TYPE(C_PTR), VALUE :: tconv
         TYPE(C_PTR), VALUE :: bkg
       END FUNCTION H5Pget_buffer
    END INTERFACE

    size = INT(H5Pget_buffer(plist_id, C_NULL_PTR, C_NULL_PTR), HSIZE_T)

    ! The C API reports a failure as zero
    hdferr = 0
    IF(size .EQ. 0) hdferr = -1

  END SUBROUTINE h5pget_buffer_f

!>
!! \ingroup FH5P
!!
!! \brief Check if fill value is defined.
!!
!! \param plist_id Dataset creation property list identifier.
!! \param flag     Fill value status flag. Possible values are:
!!                 \li H5D_FILL_VALUE_ERROR_F
!!                 \li H5D_FILL_VALUE_UNDEFINED_F
!!                 \li H5D_FILL_VALUE_DEFAULT_F
!!                 \li H5D_FILL_VALUE_USER_DEFINED_F
!! \param hdferr   \fortran_error
!!
!! See C API: @ref H5Pfill_value_defined()
!!
  SUBROUTINE h5pfill_value_defined_f(plist_id, flag, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: plist_id
    INTEGER, INTENT(OUT) :: flag
                                            !  H5D_FILL_VALUE_USER_DEFINED_F
    INTEGER, INTENT(OUT) :: hdferr
    INTEGER(C_INT) :: c_flag

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pfill_value_defined(plist_id, flag) BIND(C, NAME='H5Pfill_value_defined')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: plist_id
         INTEGER(C_INT) :: flag
       END FUNCTION H5Pfill_value_defined
    END INTERFACE

    hdferr = INT(H5Pfill_value_defined(plist_id, c_flag))
    IF(hdferr .LT. 0) RETURN

    flag = INT(c_flag)

  END SUBROUTINE h5pfill_value_defined_f

!>
!! \ingroup FH5P
!!
!! \brief Set space allocation time for dataset during creation.
!!
!! \param plist_id Dataset creation property list identifier.
!! \param flag     Allocation time flag: Possible values are:
!!                 \li H5D_ALLOC_TIME_ERROR_F
!!                 \li H5D_ALLOC_TIME_DEFAULT_F
!!                 \li H5D_ALLOC_TIME_EARLY_F
!!                 \li H5D_ALLOC_TIME_LATE_F
!!                 \li H5D_ALLOC_TIME_INCR_F
!! \param hdferr   \fortran_error
!!
!! See C API: @ref H5Pset_alloc_time()
!!
  SUBROUTINE h5pset_alloc_time_f(plist_id, flag, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: plist_id
    INTEGER, INTENT(IN) :: flag
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_alloc_time(plist_id, flag) BIND(C, NAME='H5Pset_alloc_time')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: plist_id
         INTEGER(C_INT), VALUE :: flag
       END FUNCTION H5Pset_alloc_time
    END INTERFACE

    hdferr = INT(H5Pset_alloc_time(plist_id, INT(flag, C_INT)))

  END SUBROUTINE h5pset_alloc_time_f

!>
!! \ingroup FH5P
!!
!! \brief Get space allocation time for dataset during creation.
!!
!! \param plist_id Dataset creation property list identifier.
!! \param flag     Allocation time flag. Possible values are:
!!                 \li H5D_ALLOC_TIME_ERROR_F
!!                 \li H5D_ALLOC_TIME_DEFAULT_F
!!                 \li H5D_ALLOC_TIME_EARLY_F
!!                 \li H5D_ALLOC_TIME_LATE_F
!!                 \li H5D_ALLOC_TIME_INCR_F
!! \param hdferr   \fortran_error
!!
!! See C API: @ref H5Pget_alloc_time()
!!
  SUBROUTINE h5pget_alloc_time_f(plist_id, flag, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: plist_id
    INTEGER, INTENT(OUT) :: flag
    INTEGER, INTENT(OUT) :: hdferr
    INTEGER(C_INT) :: c_flag

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_alloc_time(plist_id, flag) BIND(C, NAME='H5Pget_alloc_time')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: plist_id
         INTEGER(C_INT) :: flag
       END FUNCTION H5Pget_alloc_time
    END INTERFACE

    hdferr = INT(H5Pget_alloc_time(plist_id, c_flag))
    IF(hdferr .LT. 0) RETURN

    flag = INT(c_flag)

  END SUBROUTINE h5pget_alloc_time_f

!>
!! \ingroup FH5P
!!
!! \brief Set fill value writing time for dataset
!!
!! \param plist_id Dataset creation property list identifier.
!! \param flag     Fill time flag: Possible values are:
!!                 \li H5D_FILL_TIME_ERROR_F
!!                 \li H5D_FILL_TIME_ALLOC_F
!!                 \li H5D_FILL_TIME_NEVER_F
!! \param hdferr   \fortran_error
!!
!! See C API: @ref H5Pset_fill_time()
!!
  SUBROUTINE h5pset_fill_time_f(plist_id, flag, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: plist_id
    INTEGER, INTENT(IN) :: flag
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_fill_time(plist_id, flag) BIND(C, NAME='H5Pset_fill_time')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: plist_id
         INTEGER(C_INT), VALUE :: flag
       END FUNCTION H5Pset_fill_time
    END INTERFACE

    hdferr = INT(H5Pset_fill_time(plist_id, INT(flag, C_INT)))

  END SUBROUTINE h5pset_fill_time_f

!>
!! \ingroup FH5P
!!
!! \brief Get fill value writing time for dataset
!!
!! \param plist_id Dataset creation property list identifier.
!!
!! \param flag     Fill time flag. Possible values are:
!!                 \li H5D_FILL_TIME_ERROR_F
!!                 \li H5D_FILL_TIME_ALLOC_F
!!                 \li H5D_FILL_TIME_NEVER_F
!! \param hdferr  \fortran_error
!!
!! See C API: @ref H5Pget_fill_time()
!!
  SUBROUTINE h5pget_fill_time_f(plist_id, flag, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: plist_id
    INTEGER, INTENT(OUT) :: flag
    INTEGER, INTENT(OUT) :: hdferr
    INTEGER(C_INT) :: c_flag

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_fill_time(plist_id, flag) BIND(C, NAME='H5Pget_fill_time')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: plist_id
         INTEGER(C_INT) :: flag
       END FUNCTION H5Pget_fill_time
    END INTERFACE

    hdferr = INT(H5Pget_fill_time(plist_id, c_flag))
    IF(hdferr .LT. 0) RETURN

    flag = INT(c_flag)

  END SUBROUTINE h5pget_fill_time_f

!>
!! \ingroup FH5P
!!
!! \brief Sets the minimum size of metadata block allocations
!!
!! \param plist_id File access property list identifier.
!! \param size     Metadata block size.
!! \param hdferr   \fortran_error
!!
!! See C API: @ref H5Pset_meta_block_size()
!!
  SUBROUTINE h5pset_meta_block_size_f(plist_id, size, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: plist_id
    INTEGER(HSIZE_T), INTENT(IN) :: size
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_meta_block_size(plist_id, size) BIND(C, NAME='H5Pset_meta_block_size')
         IMPORT :: C_INT, HID_T, HSIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: plist_id
         INTEGER(HSIZE_T), VALUE :: size
       END FUNCTION H5Pset_meta_block_size
    END INTERFACE

    hdferr = INT(H5Pset_meta_block_size(plist_id, size))

  END SUBROUTINE h5pset_meta_block_size_f

!>
!! \ingroup FH5P
!!
!! \brief Gets the minimum size of metadata block allocations
!!
!! \param plist_id File access property list identifier.
!! \param size     Metadata block size.
!! \param hdferr   \fortran_error
!!
!! See C API: @ref H5Pget_meta_block_size()
!!
  SUBROUTINE h5pget_meta_block_size_f(plist_id, size, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: plist_id
    INTEGER(HSIZE_T), INTENT(OUT) :: size
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_meta_block_size(plist_id, size) BIND(C, NAME='H5Pget_meta_block_size')
         IMPORT :: C_INT, HID_T, HSIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: plist_id
         INTEGER(HSIZE_T) :: size
       END FUNCTION H5Pget_meta_block_size
    END INTERFACE

    hdferr = INT(H5Pget_meta_block_size(plist_id, size))

  END SUBROUTINE h5pget_meta_block_size_f

!>
!! \ingroup FH5P
!!
!! \brief Sets the maximum size of the data sieve buffer
!!
!! \param plist_id File access property list identifier.
!! \param size     Sieve buffer size.
!! \param hdferr   \fortran_error
!!
!! See C API: @ref H5Pset_sieve_buf_size()
!!
  SUBROUTINE h5pset_sieve_buf_size_f(plist_id, size, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: plist_id
    INTEGER(SIZE_T), INTENT(IN) :: size
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_sieve_buf_size(plist_id, size) BIND(C, NAME='H5Pset_sieve_buf_size')
         IMPORT :: C_INT, HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: plist_id
         INTEGER(SIZE_T), VALUE :: size
       END FUNCTION H5Pset_sieve_buf_size
    END INTERFACE

    hdferr = INT(H5Pset_sieve_buf_size(plist_id, size))

  END SUBROUTINE h5pset_sieve_buf_size_f

!>
!! \ingroup FH5P
!!
!! \brief Gets the maximum size of the data sieve buffer
!!
!! \param plist_id File access property list identifier.
!! \param size     Sieve buffer size.
!! \param hdferr   \fortran_error
!!
!! See C API: @ref H5Pget_sieve_buf_size()
!!
  SUBROUTINE h5pget_sieve_buf_size_f(plist_id, size, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: plist_id
    INTEGER(SIZE_T), INTENT(OUT) :: size
    INTEGER, INTENT(OUT)       :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_sieve_buf_size(plist_id, size) BIND(C, NAME='H5Pget_sieve_buf_size')
         IMPORT :: C_INT, HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: plist_id
         INTEGER(SIZE_T) :: size
       END FUNCTION H5Pget_sieve_buf_size
    END INTERFACE

    hdferr = INT(H5Pget_sieve_buf_size(plist_id, size))

  END SUBROUTINE h5pget_sieve_buf_size_f

!>
!! \ingroup FH5P
!!
!! \brief Sets the minimum size of "small" raw data block
!!
!! \param plist_id File access property list identifier.
!! \param size     Small raw data block size.
!! \param hdferr   \fortran_error
!!
!! See C API: @ref H5Pset_small_data_block_size()
!!
  SUBROUTINE h5pset_small_data_block_size_f(plist_id, size, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: plist_id
    INTEGER(HSIZE_T), INTENT(IN) :: size
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_small_data_block_size(plist_id, size) &
            BIND(C, NAME='H5Pset_small_data_block_size')
         IMPORT :: C_INT, HID_T, HSIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: plist_id
         INTEGER(HSIZE_T), VALUE :: size
       END FUNCTION H5Pset_small_data_block_size
    END INTERFACE

    hdferr = INT(H5Pset_small_data_block_size(plist_id, size))

  END SUBROUTINE h5pset_small_data_block_size_f

!>
!! \ingroup FH5P
!!
!! \brief Gets the minimum size of "small" raw data block
!!
!! \param plist_id File access property list identifier.
!! \param size     Small raw data block size.
!! \param hdferr   \fortran_error
!!
!! See C API: @ref H5Pget_small_data_block_size()
!!
  SUBROUTINE h5pget_small_data_block_size_f(plist_id, size, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: plist_id
    INTEGER(HSIZE_T), INTENT(OUT) :: size
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_small_data_block_size(plist_id, size) &
            BIND(C, NAME='H5Pget_small_data_block_size')
         IMPORT :: C_INT, HID_T, HSIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: plist_id
         INTEGER(HSIZE_T) :: size
       END FUNCTION H5Pget_small_data_block_size
    END INTERFACE

    hdferr = INT(H5Pget_small_data_block_size(plist_id, size))

  END SUBROUTINE h5pget_small_data_block_size_f

!>
!! \ingroup FH5P
!!
!! \brief Set the number of "I/O" vectors (vector size)
!!
!! \param plist_id Dataset transfer property list identifier.
!! \param size     Vector size.
!! \param hdferr   \fortran_error
!!
!! See C API: @ref H5Pset_hyper_vector_size()
!!
  SUBROUTINE h5pset_hyper_vector_size_f(plist_id, size, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: plist_id
    INTEGER(SIZE_T), INTENT(IN) :: size
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_hyper_vector_size(plist_id, size) &
            BIND(C, NAME='H5Pset_hyper_vector_size')
         IMPORT :: C_INT, HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: plist_id
         INTEGER(SIZE_T), VALUE :: size
       END FUNCTION H5Pset_hyper_vector_size
    END INTERFACE

    hdferr = INT(H5Pset_hyper_vector_size(plist_id, size))

  END SUBROUTINE h5pset_hyper_vector_size_f

!>
!! \ingroup FH5P
!!
!! \brief Get the number of "I/O" vectors (vector size)
!!
!! \param plist_id Dataset transfer property list identifier.
!! \param size     Vector size.
!! \param hdferr   \fortran_error
!!
!! See C API: @ref H5Pget_hyper_vector_size()
!!
  SUBROUTINE h5pget_hyper_vector_size_f(plist_id, size, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: plist_id
    INTEGER(SIZE_T), INTENT(OUT) :: size
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_hyper_vector_size(plist_id, size) &
            BIND(C, NAME='H5Pget_hyper_vector_size')
         IMPORT :: C_INT, HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: plist_id
         INTEGER(SIZE_T) :: size
       END FUNCTION H5Pget_hyper_vector_size
    END INTERFACE

    hdferr = INT(H5Pget_hyper_vector_size(plist_id, size))

  END SUBROUTINE h5pget_hyper_vector_size_f

!>
!! \ingroup FH5P
!!
!! \brief Queries whether a property name exists in a property list or class.
!!
!! \param prp_id Property list identifier to query.
!! \param name   Name of property to check for.
!! \param flag   Logical flag.
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pexist()
!!
  SUBROUTINE h5pexist_f(prp_id, name, flag, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    CHARACTER(LEN=*), INTENT(IN) :: name
    LOGICAL, INTENT(OUT) :: flag
    INTEGER, INTENT(OUT) :: hdferr
    CHARACTER(LEN=LEN_TRIM(name)+1,KIND=C_CHAR) :: c_name
    INTEGER(C_INT) :: c_status

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pexist(prp_id, name) BIND(C, NAME='H5Pexist')
         IMPORT :: C_CHAR, C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: name
       END FUNCTION H5Pexist
    END INTERFACE

    c_name = TRIM(name)//C_NULL_CHAR

    c_status = H5Pexist(prp_id, c_name)

    flag = c_status .GT. 0_C_INT
    hdferr = 0
    IF(c_status .LT. 0_C_INT) hdferr = -1

  END SUBROUTINE h5pexist_f

!>
!! \ingroup FH5P
!!
!! \brief Queries the size of a property value in bytes.
!!
!! \param prp_id Property list identifier to query.
!! \param name   Name of property to query.
!! \param size   Size of property in bytes.
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pget_size()
!!
  SUBROUTINE h5pget_size_f(prp_id, name, size, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    CHARACTER(LEN=*), INTENT(IN) :: name
    INTEGER(SIZE_T), INTENT(OUT) :: size
    INTEGER, INTENT(OUT) :: hdferr
    CHARACTER(LEN=LEN_TRIM(name)+1,KIND=C_CHAR) :: c_name

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_size(prp_id, name, size) BIND(C, NAME='H5Pget_size')
         IMPORT :: C_CHAR, C_INT, HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: name
         INTEGER(SIZE_T) :: size
       END FUNCTION H5Pget_size
    END INTERFACE

    c_name = TRIM(name)//C_NULL_CHAR

    hdferr = INT(H5Pget_size(prp_id, c_name, size))

  END SUBROUTINE h5pget_size_f

!>
!! \ingroup FH5P
!!
!! \brief Queries number of properties in property list or class
!!
!! \param prp_id Iproperty list identifier to query.
!! \param nprops Number of properties in property object.
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pget_nprops()
!!
  SUBROUTINE h5pget_nprops_f(prp_id, nprops, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER(SIZE_T), INTENT(OUT) :: nprops
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_nprops(prp_id, nprops) BIND(C, NAME='H5Pget_nprops')
         IMPORT :: C_INT, HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         INTEGER(SIZE_T) :: nprops
       END FUNCTION H5Pget_nprops
    END INTERFACE

    hdferr = INT(H5Pget_nprops(prp_id, nprops))

  END SUBROUTINE h5pget_nprops_f

!>
!! \ingroup FH5P
!!
!! \brief Queries the name of a class.
!!
!! \param prp_id  Property list identifier to query.
!! \param name    Name of a class.
!! \param size    Actual length of the class name.
!!                NOTE: If provided buffer "name" is smaller, than name will be
!!                      truncated to fit into provided user buffer.
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pget_class_name()
!!
  SUBROUTINE h5pget_class_name_f(prp_id, name, size, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    CHARACTER(LEN=*), INTENT(OUT) :: name
    INTEGER, INTENT(OUT) :: size
    INTEGER, INTENT(OUT) :: hdferr
    TYPE(C_PTR) :: c_ptr_name
    CHARACTER(KIND=C_CHAR), DIMENSION(:), POINTER :: c_name
    INTEGER(SIZE_T) :: c_len, i
    INTEGER(C_INT) :: status

    INTERFACE
       TYPE(C_PTR) FUNCTION H5Pget_class_name(prp_id) BIND(C, NAME='H5Pget_class_name')
         IMPORT :: C_PTR, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
       END FUNCTION H5Pget_class_name
    END INTERFACE
    INTERFACE
       INTEGER(C_INT) FUNCTION H5free_memory(mem) BIND(C, NAME='H5free_memory')
         IMPORT :: C_INT, C_PTR
         IMPLICIT NONE
         TYPE(C_PTR), VALUE :: mem
       END FUNCTION H5free_memory
    END INTERFACE
    INTERFACE
       INTEGER(C_SIZE_T) FUNCTION strlen(s) BIND(C, NAME='strlen')
         IMPORT :: C_PTR, C_SIZE_T
         IMPLICIT NONE
         TYPE(C_PTR), VALUE :: s
       END FUNCTION strlen
    END INTERFACE

    c_ptr_name = H5Pget_class_name(prp_id)
    IF(.NOT. C_ASSOCIATED(c_ptr_name))THEN
       size = -1
       hdferr = -1
       RETURN
    ENDIF

    c_len = strlen(c_ptr_name)
    size = INT(c_len)

    ! The C library allocated the name; copy what fits and blank-pad the rest
    CALL C_F_POINTER(c_ptr_name, c_name, (/c_len + 1/))
    name = ' '
    DO i = 1, MIN(c_len, INT(LEN(name), SIZE_T))
       IF(c_name(i) .EQ. C_NULL_CHAR) EXIT
       name(i:i) = c_name(i)
    ENDDO

    status = H5free_memory(c_ptr_name)
    hdferr = 0

  END SUBROUTINE h5pget_class_name_f

!>
!! \ingroup FH5P
!!
!! \brief Retrieves the parent class of a generic property class.
!!
!! \param prp_id    Property list identifier to query.
!! \param parent_id Identifier of the parent class.
!! \param hdferr:   \fortran_error
!!
!! See C API: @ref H5Pget_class_parent()
!!
  SUBROUTINE h5pget_class_parent_f(prp_id, parent_id, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER(HID_T), INTENT(OUT) :: parent_id
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(HID_T) FUNCTION H5Pget_class_parent(prp_id) BIND(C, NAME='H5Pget_class_parent')
         IMPORT :: HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
       END FUNCTION H5Pget_class_parent
    END INTERFACE

    parent_id = H5Pget_class_parent(prp_id)

    hdferr = 0
    IF(parent_id .LT. 0) hdferr = -1

  END SUBROUTINE h5pget_class_parent_f

!>
!! \ingroup FH5P
!!
!! \brief Determines whether a property list is a member of a class.
!!
!! \param plist   Property list identifier.
!! \param pclass  Identifier of the property class.
!! \param flag    TRUE. if a member, .FALSE. otherwise.
!! \param hdferr  \fortran_error
!!
!! See C API: @ref H5Pisa_class()
!!
  SUBROUTINE h5pisa_class_f(plist, pclass, flag, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: plist
    INTEGER(HID_T), INTENT(IN) :: pclass
    LOGICAL, INTENT(OUT) :: flag
    INTEGER, INTENT(OUT) :: hdferr
    INTEGER(C_INT) :: c_status

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pisa_class(plist, pclass) BIND(C, NAME='H5Pisa_class')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: plist
         INTEGER(HID_T), VALUE :: pclass
       END FUNCTION H5Pisa_class
    END INTERFACE

    c_status = H5Pisa_class(plist, pclass)

    flag = c_status .GT. 0_C_INT
    hdferr = 0
    IF(c_status .LT. 0_C_INT) hdferr = -1

  END SUBROUTINE h5pisa_class_f

!>
!! \ingroup FH5P
!!
!! \brief Copies a property from one list or class to another.
!!
!! \param dst_id  Identifier of the destination property list.
!! \param src_id  Identifier of the source property list.
!! \param name    Name of the property to copy.
!! \param hdferr  \fortran_error
!!
!! See C API: @ref H5Pcopy_prop()
!!
  SUBROUTINE h5pcopy_prop_f(dst_id, src_id, name, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: dst_id
    INTEGER(HID_T), INTENT(IN) :: src_id
    CHARACTER(LEN=*), INTENT(IN) :: name
    INTEGER, INTENT(OUT) :: hdferr
    CHARACTER(LEN=LEN_TRIM(name)+1,KIND=C_CHAR) :: c_name

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pcopy_prop(dst_id, src_id, name) BIND(C, NAME='H5Pcopy_prop')
         IMPORT :: C_CHAR, C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: dst_id
         INTEGER(HID_T), VALUE :: src_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: name
       END FUNCTION H5Pcopy_prop
    END INTERFACE

    c_name = TRIM(name)//C_NULL_CHAR

    hdferr = INT(H5Pcopy_prop(dst_id, src_id, c_name))

  END SUBROUTINE h5pcopy_prop_f

!>
!! \ingroup FH5P
!!
!! \brief Removes a property from a property list.
!!
!! \param plid    Property list identofoer.
!! \param name    Name of the property to remove.
!! \param hdferr  \fortran_error
!!
!! See C API: @ref H5Premove()
!!
  SUBROUTINE h5premove_f(plid, name, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: plid
    CHARACTER(LEN=*), INTENT(IN) :: name
    INTEGER, INTENT(OUT) :: hdferr
    CHARACTER(LEN=LEN_TRIM(name)+1,KIND=C_CHAR) :: c_name

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Premove(plid, name) BIND(C, NAME='H5Premove')
         IMPORT :: C_CHAR, C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: plid
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: name
       END FUNCTION H5Premove
    END INTERFACE

    c_name = TRIM(name)//C_NULL_CHAR

    hdferr = INT(H5Premove(plid, c_name))

  END SUBROUTINE h5premove_f

!>
!! \ingroup FH5P
!!
!! \brief Removes a property from a property list class.
!!
!! \param class   Property list class identifier.
!! \param name    Name of the property to remove.
!! \param hdferr  \fortran_error
!!
!! See C API: @ref H5Punregister()
!!
  SUBROUTINE h5punregister_f(class, name, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: class
    CHARACTER(LEN=*), INTENT(IN) :: name
    INTEGER, INTENT(OUT) :: hdferr
    CHARACTER(LEN=LEN_TRIM(name)+1,KIND=C_CHAR) :: c_name

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Punregister(class, name) BIND(C, NAME='H5Punregister')
         IMPORT :: C_CHAR, C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: class
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: name
       END FUNCTION H5Punregister
    END INTERFACE

    c_name = TRIM(name)//C_NULL_CHAR

    hdferr = INT(H5Punregister(class, c_name))

  END SUBROUTINE h5punregister_f

!>
!! \ingroup FH5P
!!
!! \brief Closes an existing property list class.
!!
!! \param class  Property list class identifier.
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pclose_class()
!!
  SUBROUTINE h5pclose_class_f(class, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: class
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pclose_class(class) BIND(C, NAME='H5Pclose_class')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: class
       END FUNCTION H5Pclose_class
    END INTERFACE

    hdferr = INT(H5Pclose_class(class))

  END SUBROUTINE h5pclose_class_f

!>
!! \ingroup FH5P
!!
!! \brief Sets shuffling filter
!!
!! \param prp_id Dataset creation property list identifier.
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pset_shuffle()
!!
  SUBROUTINE h5pset_shuffle_f(prp_id, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_shuffle(prp_id) BIND(C, NAME='H5Pset_shuffle')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
       END FUNCTION H5Pset_shuffle
    END INTERFACE

    hdferr = INT(H5Pset_shuffle(prp_id))

  END SUBROUTINE h5pset_shuffle_f

!>
!! \ingroup FH5P
!!
!! \brief Enables/disables error detecting
!!
!! \param prp_id Dataset creation property list identifier.
!! \param flag   EDC flag. Possible values:
!!               \li H5Z_DISABLE_EDC_F
!!               \li H5Z_ENABLE_EDC_F
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pset_edc_check()
!!
  SUBROUTINE h5pset_edc_check_f(prp_id, flag, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, INTENT(IN) :: flag
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_edc_check(prp_id, flag) BIND(C, NAME='H5Pset_edc_check')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         INTEGER(C_INT), VALUE :: flag
       END FUNCTION H5Pset_edc_check
    END INTERFACE

    hdferr = INT(H5Pset_edc_check(prp_id, INT(flag, C_INT)))

  END SUBROUTINE h5pset_edc_check_f

!>
!! \ingroup FH5P
!!
!! \brief Determines whether error-detection is enabled for dataset reads.
!!
!! \param prp_id Dataset creation property list identifier.
!! \param flag   EDC flag; possible values:
!!               \li H5Z_DISABLE_EDC_F
!!               \li H5Z_ENABLE_EDC_F
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pget_edc_check()
!!
  SUBROUTINE h5pget_edc_check_f(prp_id, flag, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, INTENT(OUT) :: flag
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_edc_check(prp_id) BIND(C, NAME='H5Pget_edc_check')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
       END FUNCTION H5Pget_edc_check
    END INTERFACE

    flag = INT(H5Pget_edc_check(prp_id))

    hdferr = 0
    IF(flag .LT. 0) hdferr = -1

  END SUBROUTINE h5pget_edc_check_f

!>
!! \ingroup FH5P
!!
!! \brief Sets Fletcher32 checksum of EDC for a dataset creation property list.
!!
!! \param prp_id Dataset creation property list identifier.
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pset_fletcher32()
!!
  SUBROUTINE h5pset_fletcher32_f(prp_id, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_fletcher32(prp_id) BIND(C, NAME='H5Pset_fletcher32')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
       END FUNCTION H5Pset_fletcher32
    END INTERFACE

    hdferr = INT(H5Pset_fletcher32(prp_id))

  END SUBROUTINE h5pset_fletcher32_f

!>
!! \ingroup FH5P
!!
!! \brief Sets offset for family file driver.
!!
!! \param prp_id File creation property list identifier.
!! \param offset File offset.
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pset_family_offset()
!!
  SUBROUTINE h5pset_family_offset_f(prp_id, offset, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER(HSIZE_T), INTENT(IN) :: offset
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_family_offset(prp_id, offset) BIND(C, NAME='H5Pset_family_offset')
         IMPORT :: C_INT, HID_T, HSIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         INTEGER(HSIZE_T), VALUE :: offset
       END FUNCTION H5Pset_family_offset
    END INTERFACE

    hdferr = INT(H5Pset_family_offset(prp_id, offset))

  END SUBROUTINE h5pset_family_offset_f

#ifdef H5_DOXYGEN

!>
!! \ingroup FH5P
!!
!! \brief Sets up use of the multi-file driver.
!!
!! \param prp_id    File creation property list identifier.
!! \param memb_map  Mapping array.
!! \param memb_fapl Property list for each memory usage type.
!! \param memb_name Names of member file.
!! \param memb_addr Offsets within the virtual address space, from 0 (zero) to HADDR_MAX_F, at which each type of data storage begins.
!! \param relax     Flag.
!! \param hdferr    \fortran_error
!!
  SUBROUTINE h5pset_fapl_multi_l(prp_id, memb_map, memb_fapl, memb_name, memb_addr, relax, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, DIMENSION(*), INTENT(IN) :: memb_map
    INTEGER(HID_T), DIMENSION(*), INTENT(IN) :: memb_fapl
    CHARACTER(LEN=*), DIMENSION(*), INTENT(IN) :: memb_name
    REAL, DIMENSION(*), INTENT(IN) :: memb_addr
    LOGICAL, INTENT(IN) :: relax
    INTEGER, INTENT(OUT) :: hdferr
  END SUBROUTINE h5pset_fapl_multi_l

#else

!>
!! \ingroup FH5P
!!
!! \brief Sets up use of the multi-file driver.
!!
!! \param prp_id    File creation property list identifier.
!! \param memb_map  Mapping array.
!! \param memb_fapl Property list for each memory usage type.
!! \param memb_name Names of member file.
!! \param memb_addr Offsets within the virtual address space, from 0 (zero) to HADDR_MAX_F,
!!                  at which each type of data storage begins.
!! \param relax     Flag.
!! \param hdferr    \fortran_error
!!
  SUBROUTINE h5pset_fapl_multi_l(prp_id, memb_map, memb_fapl, memb_name, memb_addr, relax, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, DIMENSION(*), INTENT(IN) :: memb_map
    INTEGER(HID_T), DIMENSION(*), INTENT(IN) :: memb_fapl
    CHARACTER(LEN=*), DIMENSION(*), INTENT(IN) :: memb_name
    REAL, DIMENSION(*), INTENT(IN) :: memb_addr
    LOGICAL, INTENT(IN) :: relax
    INTEGER, INTENT(OUT) :: hdferr
    INTEGER, DIMENSION(1:H5FD_MEM_NTYPES_F) :: lenm
    INTEGER :: maxlen
    INTEGER :: flag = 0
    INTEGER :: i

    INTERFACE
       INTEGER FUNCTION h5pset_fapl_multi_c(prp_id, memb_map, memb_fapl, memb_name, lenm, &
            maxlen, memb_addr, flag) &
            BIND(C,NAME='h5pset_fapl_multi_c')
         IMPORT :: C_CHAR
         IMPORT :: HID_T
         IMPLICIT NONE
         INTEGER(HID_T), INTENT(IN) :: prp_id
         INTEGER, DIMENSION(*), INTENT(IN) :: memb_map
         INTEGER(HID_T), DIMENSION(*), INTENT(IN) :: memb_fapl
         CHARACTER(KIND=C_CHAR), DIMENSION(*), INTENT(IN) :: memb_name
         REAL, DIMENSION(*), INTENT(IN) :: memb_addr
         INTEGER, DIMENSION(*) :: lenm
         INTEGER :: maxlen
         INTEGER, INTENT(IN) :: flag
       END FUNCTION h5pset_fapl_multi_c
    END INTERFACE

    maxlen = LEN(memb_name(1))
    DO i=1, H5FD_MEM_NTYPES_F
       lenm(i) = LEN_TRIM(memb_name(i))
    ENDDO
    IF(relax) flag = 1
    hdferr = h5pset_fapl_multi_c(prp_id, memb_map, memb_fapl, memb_name, lenm, maxlen, memb_addr, flag)

  END SUBROUTINE h5pset_fapl_multi_l
!>
!! \ingroup FH5P
!!
!! \brief Sets up use of the multi-file driver.
!!
!! \param prp_id File creation property list identifier.
!! \param relax  Flag.
!! \param hdferr \fortran_error
!!
  SUBROUTINE h5pset_fapl_multi_s(prp_id, relax, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    LOGICAL, INTENT(IN) :: relax
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_fapl_multi(prp_id, memb_map, memb_fapl, memb_name, memb_addr, relax) &
            BIND(C, NAME='H5Pset_fapl_multi')
         IMPORT :: C_BOOL, C_INT, C_PTR, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         TYPE(C_PTR), VALUE :: memb_map
         TYPE(C_PTR), VALUE :: memb_fapl
         TYPE(C_PTR), VALUE :: memb_name
         TYPE(C_PTR), VALUE :: memb_addr
         LOGICAL(C_BOOL), VALUE :: relax
       END FUNCTION H5Pset_fapl_multi
    END INTERFACE

    hdferr = INT(H5Pset_fapl_multi(prp_id, C_NULL_PTR, C_NULL_PTR, C_NULL_PTR, C_NULL_PTR, HD5c_bool(relax)))

  END SUBROUTINE h5pset_fapl_multi_s
!>
!! \ingroup FH5P
!!
!! \brief Sets up use of the multi-file driver.
!!
!! \param prp_id     File creation property list identifier.
!! \param memb_map   Mapping array.
!! \param memb_fapl  Property list for each memory usage type.
!! \param memb_name  Names of member file.
!! \param memb_addr  Offsets within the virtual address space, from 0 (zero) to HADDR_MAX_F, at which
!!                   each type of data storage begins.
!! \param relax      Flag.
!! \param hdferr     \fortran_error
!! \param maxlen_out Maximum length for memb_name array element.
!!
  SUBROUTINE h5pget_fapl_multi_f(prp_id, memb_map, memb_fapl, memb_name, memb_addr, relax, hdferr, maxlen_out)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, DIMENSION(*), INTENT(OUT) :: memb_map
    INTEGER(HID_T), DIMENSION(*), INTENT(OUT) :: memb_fapl
    CHARACTER(LEN=*), DIMENSION(*), INTENT(OUT) :: memb_name
    REAL, DIMENSION(*), INTENT(OUT) :: memb_addr
    INTEGER, INTENT(OUT), OPTIONAL :: maxlen_out
    LOGICAL, INTENT(OUT) :: relax
    INTEGER, INTENT(OUT) :: hdferr

    INTEGER, DIMENSION(1:H5FD_MEM_NTYPES_F) :: lenm
    INTEGER :: maxlen
    INTEGER :: c_maxlen_out
    INTEGER :: flag
    INTEGER :: i

    INTERFACE
       INTEGER FUNCTION h5pget_fapl_multi_c(prp_id, memb_map, memb_fapl, memb_name, lenm, &
            maxlen, memb_addr, flag, c_maxlen_out) &
            BIND(C,NAME='h5pget_fapl_multi_c')
         IMPORT :: C_CHAR
         IMPORT :: HID_T
         IMPLICIT NONE
         INTEGER(HID_T), INTENT(IN) :: prp_id
         INTEGER, DIMENSION(*), INTENT(OUT) :: memb_map
         INTEGER(HID_T), DIMENSION(*), INTENT(OUT) :: memb_fapl
         CHARACTER(KIND=C_CHAR), DIMENSION(*), INTENT(OUT) :: memb_name
         REAL, DIMENSION(*), INTENT(OUT) :: memb_addr
         INTEGER, DIMENSION(*) :: lenm
         INTEGER :: maxlen
         INTEGER :: c_maxlen_out
         INTEGER, INTENT(OUT) :: flag
       END FUNCTION h5pget_fapl_multi_c
    END INTERFACE

    maxlen = LEN(memb_name(1))
    DO i=1, H5FD_MEM_NTYPES_F
       lenm(i) = LEN_TRIM(memb_name(i))
    ENDDO
    hdferr = h5pget_fapl_multi_c(prp_id, memb_map, memb_fapl, memb_name, lenm, maxlen, memb_addr, flag, c_maxlen_out)

    relax = .TRUE.
    IF(flag .EQ. 0) relax = .FALSE.
    IF(PRESENT(maxlen_out)) maxlen_out = c_maxlen_out
  END SUBROUTINE h5pget_fapl_multi_f
#endif
!>
!! \ingroup FH5P
!!
!! \brief Sets up use of szip compression
!!
!! \param prp_id           Dataset creation property list identifier.
!! \param options_mask     A bit-mask conveying the desired SZIP options. Current valid values in Fortran are:
!!                         \li H5_SZIP_EC_OM_F
!!                         \li H5_SZIP_NN_OM_F
!! \param pixels_per_block Szip parameters.
!! \param hdferr           \fortran_error
!!
!! See C API: @ref H5Pset_szip()
!!
  SUBROUTINE h5pset_szip_f(prp_id, options_mask, pixels_per_block, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, INTENT(IN) :: options_mask
                                         !    H5_SZIP_NN_OM_F
    INTEGER, INTENT(IN) :: pixels_per_block
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_szip(prp_id, options_mask, pixels_per_block) BIND(C, NAME='H5Pset_szip')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         INTEGER(C_INT), VALUE :: options_mask
         INTEGER(C_INT), VALUE :: pixels_per_block
       END FUNCTION H5Pset_szip
    END INTERFACE

    hdferr = INT(H5Pset_szip(prp_id, INT(options_mask, C_INT), INT(pixels_per_block, C_INT)))

  END SUBROUTINE h5pset_szip_f

!>
!! \ingroup FH5P
!!
!! \brief Checks if all filters set in the dataset creation property list are available.
!!
!! \param prp_id Data creation property list identifier.
!! \param flag   .TRUE. if all filters are available, .FALSE. otherwise.
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pall_filters_avail()
!!
  SUBROUTINE h5pall_filters_avail_f(prp_id, flag, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    LOGICAL, INTENT(OUT) :: flag
    INTEGER, INTENT(OUT) :: hdferr
    INTEGER(C_INT) :: c_status

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pall_filters_avail(prp_id) BIND(C, NAME='H5Pall_filters_avail')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
       END FUNCTION H5Pall_filters_avail
    END INTERFACE

    c_status = H5Pall_filters_avail(prp_id)

    flag = c_status .GT. 0_C_INT
    hdferr = 0
    IF(c_status .LT. 0_C_INT) hdferr = -1

  END SUBROUTINE h5pall_filters_avail_f

!>
!! \ingroup FH5P
!!
!! \brief Returns information about a filter in a pipeline
!!
!! \param prp_id    Data creation or transfer property list identifier
!! \param filter_id Filter identifier.
!! \param flags     Bit vector specifying certain general properties of the filter
!! \param cd_nelmts Number of elements in cd_values.
!! \param cd_values Auxiliary data for the filter.
!! \param namelen   Number of characters in the name buffer.
!! \param name      Buffer to retrieve filter name.
!! \param hdferr    \fortran_error
!!
!! See C API: @ref H5Pget_filter_by_id2()
!!
  SUBROUTINE h5pget_filter_by_id_f(prp_id, filter_id, flags, cd_nelmts, cd_values, namelen, name, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, INTENT(IN) :: filter_id
    INTEGER(SIZE_T), INTENT(INOUT) :: cd_nelmts
    INTEGER, DIMENSION(*), INTENT(OUT) :: cd_values
    INTEGER, INTENT(OUT) :: flags
    INTEGER(SIZE_T), INTENT(IN) :: namelen
    CHARACTER(LEN=*), INTENT(OUT) :: name
    INTEGER, INTENT(OUT) :: hdferr
    CHARACTER(LEN=1,KIND=C_CHAR), DIMENSION(1:namelen+1) :: c_name
    INTEGER(C_INT), DIMENSION(:), ALLOCATABLE :: c_cd_values
    INTEGER(C_INT) :: c_flags
    INTEGER(C_INT) :: c_filter
    INTEGER(SIZE_T) :: cd_nelmts_in, i

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_filter_by_id2(prp_id, filter_id, flags, cd_nelmts, cd_values, namelen, name, filter_config) &
            BIND(C, NAME='H5Pget_filter_by_id2')
         IMPORT :: C_CHAR, C_INT, C_PTR, HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         INTEGER(C_INT), VALUE :: filter_id
         INTEGER(C_INT) :: flags
         INTEGER(SIZE_T) :: cd_nelmts
         INTEGER(C_INT), DIMENSION(*) :: cd_values
         INTEGER(SIZE_T), VALUE :: namelen
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: name
         TYPE(C_PTR), VALUE :: filter_config
       END FUNCTION H5Pget_filter_by_id2
    END INTERFACE

    cd_nelmts_in = cd_nelmts
    ALLOCATE(c_cd_values(1:MAX(cd_nelmts_in, 1_SIZE_T)), STAT=hdferr)
    IF (hdferr .NE. 0) THEN
       hdferr = -1
       RETURN
    ENDIF
    c_name(1) = C_NULL_CHAR

    c_filter = H5Pget_filter_by_id2(prp_id, INT(filter_id, C_INT), c_flags, cd_nelmts, c_cd_values, &
         namelen + 1_SIZE_T, c_name, C_NULL_PTR)
    IF(c_filter .LT. 0_C_INT)THEN
       DEALLOCATE(c_cd_values)
       hdferr = -1
       RETURN
    ENDIF
    flags = INT(c_flags)

    ! C reports how many values the filter has, which may exceed the room given
    DO i = 1, MIN(cd_nelmts, cd_nelmts_in)
       cd_values(i) = INT(c_cd_values(i))
    ENDDO
    DEALLOCATE(c_cd_values)

    name = ' '
    DO i = 1, MIN(namelen, INT(LEN(name), SIZE_T))
       IF(c_name(i) .EQ. C_NULL_CHAR) EXIT
       name(i:i) = c_name(i)
    ENDDO

    hdferr = 0

  END SUBROUTINE h5pget_filter_by_id_f

!>
!! \ingroup FH5P
!!
!! \brief Adds a filter to the filter pipeline.
!!
!! \param prp_id    Data creation or transfer property list identifier
!! \param filter    Filter to be modified.
!! \param flags     Bit vector specifying certain general properties of the filter
!! \param cd_nelmts Number of elements in cd_values.
!! \param cd_values Auxiliary data for the filter.
!! \param hdferr    \fortran_error
!!
!! See C API: @ref H5Pmodify_filter()
!!
  SUBROUTINE h5pmodify_filter_f(prp_id, filter, flags, cd_nelmts, cd_values,  hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, INTENT(IN) :: filter
    INTEGER, INTENT(IN) :: flags
    INTEGER(SIZE_T), INTENT(IN) :: cd_nelmts
    INTEGER, DIMENSION(*), INTENT(IN) :: cd_values
    INTEGER, INTENT(OUT) :: hdferr
    ! Filter parameters are unsigned integers in C
    INTEGER(C_INT), DIMENSION(:), ALLOCATABLE :: c_cd_values
    INTEGER(SIZE_T) :: i

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pmodify_filter(prp_id, filter, flags, cd_nelmts, cd_values) &
            BIND(C, NAME='H5Pmodify_filter')
         IMPORT :: C_INT, HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         INTEGER(C_INT), VALUE :: filter
         INTEGER(C_INT), VALUE :: flags
         INTEGER(SIZE_T), VALUE :: cd_nelmts
         INTEGER(C_INT), DIMENSION(*) :: cd_values
       END FUNCTION H5Pmodify_filter
    END INTERFACE

    ALLOCATE(c_cd_values(1:MAX(cd_nelmts, 1_SIZE_T)), STAT=hdferr)
    IF (hdferr .NE. 0) THEN
       hdferr = -1
       RETURN
    ENDIF
    DO i = 1, cd_nelmts
       c_cd_values(i) = INT(cd_values(i), C_INT)
    ENDDO

    hdferr = INT(H5Pmodify_filter(prp_id, INT(filter, C_INT), INT(flags, C_INT), cd_nelmts, c_cd_values))

    DEALLOCATE(c_cd_values)

  END SUBROUTINE h5pmodify_filter_f

!>
!! \ingroup FH5P
!!
!! \brief Delete one or more filters from the filter pipeline.
!!
!! \param prp_id Data creation or transfer property list identifier
!! \param filter Filter to be removed.
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Premove_filter()
!!
  SUBROUTINE h5premove_filter_f(prp_id, filter, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, INTENT(IN) :: filter
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Premove_filter(prp_id, filter) BIND(C, NAME='H5Premove_filter')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         INTEGER(C_INT), VALUE :: filter
       END FUNCTION H5Premove_filter
    END INTERFACE

    hdferr = INT(H5Premove_filter(prp_id, INT(filter, C_INT)))

  END SUBROUTINE h5premove_filter_f

!>
!! \ingroup FH5P
!!
!! \brief Retrieves attribute storage phase change thresholds
!!
!! \param ocpl_id     Object (dataset or group) creation property list identifier.
!! \param max_compact Maximum number of attributes to be stored in compact storage (Default: 8).
!! \param min_dense   Minimum number of attributes to be stored in dense storage (Default: 6).
!! \param hdferr      \fortran_error
!!
!! See C API: @ref H5Pget_attr_phase_change()
!!
  SUBROUTINE h5pget_attr_phase_change_f(ocpl_id, max_compact, min_dense, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: ocpl_id
    INTEGER, INTENT(OUT) :: max_compact
    INTEGER, INTENT(OUT) :: min_dense
    INTEGER, INTENT(OUT) :: hdferr
    INTEGER(C_INT) :: c_max_compact
    INTEGER(C_INT) :: c_min_dense

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_attr_phase_change(ocpl_id, max_compact, min_dense) &
            BIND(C, NAME='H5Pget_attr_phase_change')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: ocpl_id
         INTEGER(C_INT) :: max_compact
         INTEGER(C_INT) :: min_dense
       END FUNCTION H5Pget_attr_phase_change
    END INTERFACE

    hdferr = INT(H5Pget_attr_phase_change(ocpl_id, c_max_compact, c_min_dense))
    IF(hdferr .LT. 0) RETURN

    max_compact = INT(c_max_compact)
    min_dense = INT(c_min_dense)

  END SUBROUTINE h5pget_attr_phase_change_f

!>
!! \ingroup FH5P
!!
!! \brief Sets tracking and indexing of attribute creation order
!!
!! \param ocpl_id         Object creation property list identifier.
!! \param crt_order_flags Flags specifying whether to track and index attribute creation order.
!! \param hdferr          \fortran_error
!!
!! See C API: @ref H5Pset_attr_creation_order()
!!
  SUBROUTINE h5pset_attr_creation_order_f(ocpl_id, crt_order_flags , hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: ocpl_id
    INTEGER, INTENT(IN) :: crt_order_flags
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_attr_creation_order(ocpl_id, crt_order_flags) &
            BIND(C, NAME='H5Pset_attr_creation_order')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: ocpl_id
         INTEGER(C_INT), VALUE :: crt_order_flags
       END FUNCTION H5Pset_attr_creation_order
    END INTERFACE

    hdferr = INT(H5Pset_attr_creation_order(ocpl_id, INT(crt_order_flags, C_INT)))

  END SUBROUTINE h5pset_attr_creation_order_f

!>
!! \ingroup FH5P
!!
!! \brief Sets number of shared object header message indexes
!!
!! \param plist_id File creation property list.
!! \param nindexes Number of shared object header message indexes to be available in files created with this property list.
!! \param hdferr   \fortran_error
!!
!! See C API: @ref H5Pset_shared_mesg_nindexes()
!!
  SUBROUTINE h5pset_shared_mesg_nindexes_f( plist_id, nindexes, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: plist_id
    INTEGER, INTENT(IN) :: nindexes
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_shared_mesg_nindexes(plist_id, nindexes) &
            BIND(C, NAME='H5Pset_shared_mesg_nindexes')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: plist_id
         INTEGER(C_INT), VALUE :: nindexes
       END FUNCTION H5Pset_shared_mesg_nindexes
    END INTERFACE

    hdferr = INT(H5Pset_shared_mesg_nindexes(plist_id, INT(nindexes, C_INT)))

  END SUBROUTINE h5pset_shared_mesg_nindexes_f

!>
!! \ingroup FH5P
!!
!! \brief Configures the specified shared object header message index
!!
!! \param fcpl_id         File creation property list identifier.
!! \param index_num       Index being configured.
!! \param mesg_type_flags Types of messages that should be stored in this index.
!! \param min_mesg_size   Minimum message size.
!! \param hdferr          \fortran_error
!!
!! See C API: @ref H5Pset_shared_mesg_index()
!!
  SUBROUTINE h5pset_shared_mesg_index_f(fcpl_id, index_num, mesg_type_flags, min_mesg_size, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: fcpl_id
    INTEGER, INTENT(IN) :: index_num
    INTEGER, INTENT(IN) :: mesg_type_flags
    INTEGER, INTENT(IN) :: min_mesg_size
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_shared_mesg_index(fcpl_id, index_num, mesg_type_flags, min_mesg_size) &
            BIND(C, NAME='H5Pset_shared_mesg_index')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: fcpl_id
         INTEGER(C_INT), VALUE :: index_num
         INTEGER(C_INT), VALUE :: mesg_type_flags
         INTEGER(C_INT), VALUE :: min_mesg_size
       END FUNCTION H5Pset_shared_mesg_index
    END INTERFACE

    hdferr = INT(H5Pset_shared_mesg_index(fcpl_id, INT(index_num, C_INT), &
         INT(mesg_type_flags, C_INT), INT(min_mesg_size, C_INT)))

  END SUBROUTINE h5pset_shared_mesg_index_f

!>
!! \ingroup FH5P
!!
!! \brief Retrieves tracking and indexing settings for attribute creation order
!!
!! \param ocpl_id         Object (group or dataset) creation property list identifier.
!! \param crt_order_flags Flags specifying whether to track and index attribute creation order.
!! \param hdferr          \fortran_error
!!
!! See C API: @ref H5Pget_attr_creation_order()
!!
  SUBROUTINE h5pget_attr_creation_order_f(ocpl_id, crt_order_flags, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: ocpl_id
    INTEGER, INTENT(OUT) :: crt_order_flags
    INTEGER, INTENT(OUT) :: hdferr
    INTEGER(C_INT) :: c_crt_order_flags

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_attr_creation_order(ocpl_id, crt_order_flags) &
            BIND(C, NAME='H5Pget_attr_creation_order')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: ocpl_id
         INTEGER(C_INT) :: crt_order_flags
       END FUNCTION H5Pget_attr_creation_order
    END INTERFACE

    hdferr = INT(H5Pget_attr_creation_order(ocpl_id, c_crt_order_flags))
    IF(hdferr .LT. 0) RETURN

    crt_order_flags = INT(c_crt_order_flags)

  END SUBROUTINE h5pget_attr_creation_order_f

!>
!! \ingroup FH5P
!!
!! \brief Retrieves the lower and upper bounds on the HDF5 library release versions that indirectly
!!        determine the object format versions used when creating objects in the file.
!!
!! \param fapl_id File access property list identifier.
!! \param low     The earliest version of the library that will be used for writing objects.
!! \param high    The latest version of the library that will be used for writing objects.
!! \param hdferr  \fortran_error
!!
!! Fortran Interface:
!! See C API: @ref H5Pget_libver_bounds()
!!
  SUBROUTINE h5pget_libver_bounds_f(fapl_id, low, high, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: fapl_id
    INTEGER, INTENT(OUT) :: low
    INTEGER, INTENT(OUT) :: high
    INTEGER, INTENT(OUT) :: hdferr
    INTEGER(C_INT) :: low_c, high_c
    INTEGER(C_INT) :: hdferr_c
!
!  MS FORTRAN needs explicit interface for C functions called here.
!
    INTERFACE
       INTEGER(C_INT) FUNCTION h5pget_libver_bounds(fapl_id, low, high) &
            BIND(C,NAME='H5Pget_libver_bounds')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T) , INTENT(IN) , VALUE :: fapl_id
         INTEGER(C_INT), INTENT(OUT) :: low
         INTEGER(C_INT), INTENT(OUT) :: high
       END FUNCTION h5pget_libver_bounds
    END INTERFACE

    hdferr_c = H5Pget_libver_bounds(fapl_id, low_c, high_c)

    low  = INT(low_c)
    high = INT(high_c)

    hdferr = 0
    IF(hdferr_c.LT.0) hdferr = -1

  END SUBROUTINE h5pget_libver_bounds_f

!>
!! \ingroup FH5P
!!
!! \brief Sets bounds on library versions, and indirectly format versions, to be used when creating objects.
!!
!! \param fapl_id File access property list identifier.
!! \param low     The earliest version of the library that will be used for writing objects.
!! \param high    The latest version of the library that will be used for writing objects.
!! \param hdferr  \fortran_error
!!
!! See C API: @ref H5Pset_libver_bounds()
!!
  SUBROUTINE h5pset_libver_bounds_f(fapl_id, low, high, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: fapl_id
    INTEGER, INTENT(IN)  :: low
    INTEGER, INTENT(IN)  :: high
    INTEGER, INTENT(OUT) :: hdferr
    INTEGER(C_INT) :: hdferr_c
!
!  MS FORTRAN needs explicit interface for C functions called here.
!
    INTERFACE
       INTEGER(C_INT) FUNCTION h5pset_libver_bounds(fapl_id, low, high) &
            BIND(C,NAME='H5Pset_libver_bounds')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T),  INTENT(IN), VALUE :: fapl_id
         INTEGER(C_INT), INTENT(IN), VALUE :: low
         INTEGER(C_INT), INTENT(IN), VALUE :: high
       END FUNCTION h5pset_libver_bounds
    END INTERFACE

    hdferr_c = h5pset_libver_bounds(fapl_id, INT(low, C_INT), INT(high, C_INT))

    hdferr = 0
    IF(hdferr_c.LT.0) hdferr = -1

  END SUBROUTINE h5pset_libver_bounds_f

!>
!! \ingroup FH5P
!!
!! \brief Sets creation order tracking and indexing for links in a group.
!!
!! \param gcpl_id         Group creation property list identifier.
!! \param crt_order_flags Creation order flag(s).
!! \param hdferr          \fortran_error
!!
!! See C API: @ref H5Pset_link_creation_order()
!!
  SUBROUTINE h5pset_link_creation_order_f(gcpl_id, crt_order_flags, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: gcpl_id
    INTEGER, INTENT(IN) :: crt_order_flags
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER FUNCTION h5pset_link_creation_order(gcpl_id, crt_order_flags) &
            BIND(C,NAME='H5Pset_link_creation_order')
         IMPORT :: HID_T, C_INT
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: gcpl_id
         INTEGER(C_INT), VALUE :: crt_order_flags

       END FUNCTION H5pset_link_creation_order
    END INTERFACE

    hdferr = h5pset_link_creation_order(gcpl_id, INT(crt_order_flags, C_INT))

  END SUBROUTINE h5pset_link_creation_order_f

!>
!! \ingroup FH5P
!!
!! \brief Queries the settings for conversion between compact and dense groups.
!!
!! \param gcpl_id     Group creation property list identifier.
!! \param max_compact Maximum number of attributes to be stored in compact storage.
!! \param min_dense   Minimum number of attributes to be stored in dense storage.
!! \param hdferr      \fortran_error
!!
!! See C API: @ref H5Pget_link_phase_change()
!!
  SUBROUTINE h5pget_link_phase_change_f(gcpl_id, max_compact, min_dense, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: gcpl_id
    INTEGER, INTENT(OUT) :: max_compact
    INTEGER, INTENT(OUT) :: min_dense
    INTEGER, INTENT(OUT) :: hdferr
    INTEGER(C_INT) :: c_max_compact
    INTEGER(C_INT) :: c_min_dense

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_link_phase_change(gcpl_id, max_compact, min_dense) &
            BIND(C, NAME='H5Pget_link_phase_change')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: gcpl_id
         INTEGER(C_INT) :: max_compact
         INTEGER(C_INT) :: min_dense
       END FUNCTION H5Pget_link_phase_change
    END INTERFACE

    hdferr = INT(H5Pget_link_phase_change(gcpl_id, c_max_compact, c_min_dense))
    IF(hdferr .LT. 0) RETURN

    max_compact = INT(c_max_compact)
    min_dense = INT(c_min_dense)

  END SUBROUTINE h5pget_link_phase_change_f

!>
!! \ingroup FH5P
!!
!! \brief Returns whether times are tracked for an object.
!!
!! \param plist_id Property list id.
!! \param flag     Object timestamp setting, .TRUE. or .FALSE.
!! \param hdferr   \fortran_error
!!
!! See C API: @ref H5Pget_obj_track_times()
!!
  SUBROUTINE h5pget_obj_track_times_f(plist_id, flag, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: plist_id
    LOGICAL, INTENT(OUT) :: flag
    INTEGER, INTENT(OUT) :: hdferr
    LOGICAL(C_BOOL) :: c_flag

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_obj_track_times(plist_id, flag) BIND(C, NAME='H5Pget_obj_track_times')
         IMPORT :: C_BOOL, C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: plist_id
         LOGICAL(C_BOOL) :: flag
       END FUNCTION H5Pget_obj_track_times
    END INTERFACE

    hdferr = INT(H5Pget_obj_track_times(plist_id, c_flag))
    IF(hdferr .LT. 0) RETURN

    flag = LOGICAL(c_flag)

  END SUBROUTINE h5pget_obj_track_times_f

!>
!! \ingroup FH5P
!!
!! \brief Set whether the birth, access, modification & change times for an object are stored.
!!
!! \param plist_id Property list id.
!! \param flag     Object timestamp setting, .TRUE. or .FALSE.
!! \param hdferr   \fortran_error
!!
!! See C API: @ref H5Pset_obj_track_times()
!!
  SUBROUTINE h5pset_obj_track_times_f(plist_id, flag, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: plist_id
    LOGICAL, INTENT(IN) :: flag
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_obj_track_times(plist_id, flag) BIND(C, NAME='H5Pset_obj_track_times')
         IMPORT :: C_BOOL, C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: plist_id
         LOGICAL(C_BOOL), VALUE :: flag
       END FUNCTION H5Pset_obj_track_times
    END INTERFACE

    hdferr = INT(H5Pset_obj_track_times(plist_id, HD5c_bool(flag)))

  END SUBROUTINE h5pset_obj_track_times_f

!>
!! \ingroup FH5P
!!
!! \brief Specifies in property list whether to create missing intermediate groups.
!!
!! \param lcpl_id            Link creation property list identifier.
!! \param crt_intermed_group Specifies whether to create intermediate groups upon the creation of an object.
!! \param hdferr             \fortran_error
!!
!! See C API: @ref H5Pset_create_intermediate_group()
!!
  SUBROUTINE h5pset_create_inter_group_f(lcpl_id, crt_intermed_group, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: lcpl_id
    INTEGER, INTENT(IN) :: crt_intermed_group
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_create_intermediate_group(lcpl_id, crt_intermed_group) &
            BIND(C, NAME='H5Pset_create_intermediate_group')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: lcpl_id
         INTEGER(C_INT), VALUE :: crt_intermed_group
       END FUNCTION H5Pset_create_intermediate_group
    END INTERFACE

    hdferr = INT(H5Pset_create_intermediate_group(lcpl_id, INT(crt_intermed_group, C_INT)))

  END SUBROUTINE h5pset_create_inter_group_f

!>
!! \ingroup FH5P
!!
!! \brief Queries whether link creation order is tracked and/or indexed in a group.
!!
!! \param gcpl_id         Group creation property list identifier.
!! \param crt_order_flags Creation order flag(s).
!! \param hdferr          \fortran_error
!!
!! See C API: @ref H5Pget_link_creation_order()
!!
  SUBROUTINE h5pget_link_creation_order_f(gcpl_id, crt_order_flags, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: gcpl_id
    INTEGER, INTENT(OUT) :: crt_order_flags
    INTEGER, INTENT(OUT) :: hdferr

    INTEGER(C_INT) :: c_crt_order_flags
    INTERFACE
       INTEGER FUNCTION h5pget_link_creation_order(gcpl_id, crt_order_flags) &
            BIND(C,NAME='H5Pget_link_creation_order')
         IMPORT :: HID_T, C_INT
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: gcpl_id
         INTEGER(C_INT) :: crt_order_flags

       END FUNCTION H5pget_link_creation_order
    END INTERFACE

    hdferr = h5pget_link_creation_order(gcpl_id, c_crt_order_flags)
    crt_order_flags = INT(c_crt_order_flags)

  END SUBROUTINE h5pget_link_creation_order_f

!>
!! \ingroup FH5P
!!
!! \brief Sets the character encoding used to encode a string.
!!
!! \param plist_id Property list identifier.
!! \param encoding Valid values for encoding are:
!!                 \li H5T_CSET_ASCII_F -> US ASCII
!!                 \li H5T_CSET_UTF8_F -> UTF-8 Unicode encoding
!! \param hdferr   \fortran_error
!!
!! See C API: @ref H5Pset_char_encoding()
!!
  SUBROUTINE h5pset_char_encoding_f(plist_id, encoding, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: plist_id
    INTEGER, INTENT(IN) :: encoding
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_char_encoding(plist_id, encoding) BIND(C, NAME='H5Pset_char_encoding')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: plist_id
         INTEGER(C_INT), VALUE :: encoding
       END FUNCTION H5Pset_char_encoding
    END INTERFACE

    hdferr = INT(H5Pset_char_encoding(plist_id, INT(encoding, C_INT)))

  END SUBROUTINE h5pset_char_encoding_f

!>
!! \ingroup FH5P
!!
!! \brief Retrieves the character encoding used to create a string
!!
!! \param plist_id Property list identifier.
!! \param encoding Valid values for encoding are:
!!                 \li H5T_CSET_ASCII_F -> US ASCII
!!                 \li H5T_CSET_UTF8_F -> UTF-8 Unicode encoding
!! \param hdferr   \fortran_error
!!
!! See C API: @ref H5Pget_char_encoding()
!!
  SUBROUTINE  h5pget_char_encoding_f(plist_id, encoding, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: plist_id

    INTEGER, INTENT(OUT) :: encoding
    INTEGER, INTENT(OUT) :: hdferr
    INTEGER(C_INT) :: c_encoding

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_char_encoding(plist_id, encoding) BIND(C, NAME='H5Pget_char_encoding')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: plist_id
         INTEGER(C_INT) :: encoding
       END FUNCTION H5Pget_char_encoding
    END INTERFACE

    hdferr = INT(H5Pget_char_encoding(plist_id, c_encoding))
    IF(hdferr .LT. 0) RETURN

    encoding = INT(c_encoding)

  END SUBROUTINE h5pget_char_encoding_f

!>
!! \ingroup FH5P
!!
!! \brief Sets properties to be used when an object is copied.
!!
!! \param ocp_plist_id Object copy property list identifier.
!! \param copy_options Copy option(s) to be set.
!! \param hdferr       \fortran_error
!!
!! See C API: @ref H5Pset_copy_object()
!!
  SUBROUTINE h5pset_copy_object_f(ocp_plist_id, copy_options, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: ocp_plist_id
    INTEGER, INTENT(IN) :: copy_options
                                        !   H5O_COPY_EXPAND_REFERENCE_F
                                        !   H5O_COPY_WITHOUT_ATTR_FLAG_F
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_copy_object(ocp_plist_id, copy_options) &
            BIND(C, NAME='H5Pset_copy_object')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: ocp_plist_id
         INTEGER(C_INT), VALUE :: copy_options
       END FUNCTION H5Pset_copy_object
    END INTERFACE

    hdferr = INT(H5Pset_copy_object(ocp_plist_id, INT(copy_options, C_INT)))

  END SUBROUTINE h5pset_copy_object_f

!>
!! \ingroup FH5P
!!
!! \brief Retrieves the properties to be used when an object is copied.
!!
!! \param ocp_plist_id Object copy property list identifier.
!! \param copy_options Copy option(s) to be get.
!! \param hdferr       \fortran_error
!!
!! See C API: @ref H5Pget_copy_object()
!!
  SUBROUTINE h5pget_copy_object_f(ocp_plist_id, copy_options, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: ocp_plist_id
    INTEGER, INTENT(OUT) :: copy_options
                                               !   H5O_COPY_EXPAND_REFERENCE_F
                                               !   H5O_COPY_WITHOUT_ATTR_FLAG_F
    INTEGER, INTENT(OUT) :: hdferr
    INTEGER(C_INT) :: c_copy_options

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_copy_object(ocp_plist_id, copy_options) &
            BIND(C, NAME='H5Pget_copy_object')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: ocp_plist_id
         INTEGER(C_INT) :: copy_options
       END FUNCTION H5Pget_copy_object
    END INTERFACE

    hdferr = INT(H5Pget_copy_object(ocp_plist_id, c_copy_options))
    IF(hdferr .LT. 0) RETURN

    copy_options = INT(c_copy_options)

  END SUBROUTINE h5pget_copy_object_f

!>
!! \ingroup FH5P
!!
!! \brief Retrieves a data transform expression.
!!
!! \param plist_id   Identifier of the property list or class.
!! \param expression Buffer to hold transform expression.
!! \param hdferr     Error code:
!!                     Success:  Actual length of the expression. If provided buffer "expression" is
!!                               smaller, than expression will be truncated to fit into provided user buffer.
!!                     Failure: -1
!! \param size       Registered size of the transform expression
!!
!! See C API: @ref H5Pget_data_transform()
!!
SUBROUTINE h5pget_data_transform_f(plist_id, expression, hdferr, size)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: plist_id
    CHARACTER(LEN=*), INTENT(OUT) :: expression
    INTEGER(SIZE_T), INTENT(OUT), OPTIONAL :: size
    INTEGER, INTENT(OUT) :: hdferr
    CHARACTER(LEN=1,KIND=C_CHAR), DIMENSION(1:LEN(expression)+1) :: c_name
    INTEGER(SIZE_T) :: c_size, i

    INTERFACE
       INTEGER(SIZE_T) FUNCTION H5Pget_data_transform(plist_id, expression, size) &
            BIND(C, NAME='H5Pget_data_transform')
         IMPORT :: C_CHAR, HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: plist_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: expression
         INTEGER(SIZE_T), VALUE :: size
       END FUNCTION H5Pget_data_transform
    END INTERFACE

    c_name(1) = C_NULL_CHAR

    c_size = H5Pget_data_transform(plist_id, c_name, INT(LEN(expression)+1, SIZE_T))
    IF(c_size .LT. 0)THEN
       hdferr = -1
       RETURN
    ENDIF

    expression = ' '
    DO i = 1, MIN(INT(LEN(expression), SIZE_T), INT(LEN(expression), SIZE_T))
       IF(c_name(i) .EQ. C_NULL_CHAR) EXIT
       expression(i:i) = c_name(i)
    ENDDO

    IF(PRESENT(size)) size = c_size
    hdferr = 0

  END SUBROUTINE h5pget_data_transform_f

!>
!! \ingroup FH5P
!!
!! \brief Sets a data transform expression.
!!
!! \param plist_id   Identifier of the property list or class.
!! \param expression Buffer to hold transform expression.
!! \param hdferr     \fortran_error
!!
!! See C API: @ref H5Pset_data_transform()
!!
  SUBROUTINE h5pset_data_transform_f(plist_id, expression, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: plist_id
    CHARACTER(LEN=*), INTENT(IN) :: expression
    INTEGER, INTENT(OUT) :: hdferr
    CHARACTER(LEN=LEN_TRIM(expression)+1,KIND=C_CHAR) :: c_expression

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_data_transform(plist_id, expression) &
            BIND(C, NAME='H5Pset_data_transform')
         IMPORT :: C_CHAR, C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: plist_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: expression
       END FUNCTION H5Pset_data_transform
    END INTERFACE

    c_expression = TRIM(expression)//C_NULL_CHAR

    hdferr = INT(H5Pset_data_transform(plist_id, c_expression))

  END SUBROUTINE h5pset_data_transform_f

!>
!! \ingroup FH5P
!!
!! \brief Queries the local heap size hint for original-style groups.
!!
!! \param gcpl_id   Group creation property list identifier.
!! \param size_hint Hint for size of local heap.
!! \param hdferr    \fortran_error
!!
!! See C API: @ref H5Pget_local_heap_size_hint()
!!
  SUBROUTINE h5pget_local_heap_size_hint_f(gcpl_id, size_hint, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: gcpl_id
    INTEGER(SIZE_T), INTENT(OUT) :: size_hint
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_local_heap_size_hint(gcpl_id, size_hint) &
            BIND(C, NAME='H5Pget_local_heap_size_hint')
         IMPORT :: C_INT, HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: gcpl_id
         INTEGER(SIZE_T) :: size_hint
       END FUNCTION H5Pget_local_heap_size_hint
    END INTERFACE

    hdferr = INT(H5Pget_local_heap_size_hint(gcpl_id, size_hint))

  END SUBROUTINE h5pget_local_heap_size_hint_f

!>
!! \ingroup FH5P
!!
!! \brief Queries data required to estimate required local heap or object header size.
!!
!! \param gcpl_id         Group creation property list identifier.
!! \param est_num_entries Estimated number of links to be inserted into group.
!! \param est_name_len    Estimated average length of link names.
!! \param hdferr          \fortran_error
!!
!! See C API: @ref H5Pget_est_link_info()
!!
  SUBROUTINE h5pget_est_link_info_f(gcpl_id, est_num_entries, est_name_len, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: gcpl_id
    INTEGER, INTENT(OUT) :: est_num_entries
    INTEGER, INTENT(OUT) :: est_name_len
    INTEGER, INTENT(OUT) :: hdferr
    INTEGER(C_INT) :: c_est_num_entries
    INTEGER(C_INT) :: c_est_name_len

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_est_link_info(gcpl_id, est_num_entries, est_name_len) &
            BIND(C, NAME='H5Pget_est_link_info')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: gcpl_id
         INTEGER(C_INT) :: est_num_entries
         INTEGER(C_INT) :: est_name_len
       END FUNCTION H5Pget_est_link_info
    END INTERFACE

    hdferr = INT(H5Pget_est_link_info(gcpl_id, c_est_num_entries, c_est_name_len))
    IF(hdferr .LT. 0) RETURN

    est_num_entries = INT(c_est_num_entries)
    est_name_len = INT(c_est_name_len)

  END SUBROUTINE h5pget_est_link_info_f

!>
!! \ingroup FH5P
!!
!! \brief Sets the local heap size hint for original-style groups.
!!
!! \param gcpl_id   Group creation property list identifier.
!! \param size_hint Hint for size of local heap.
!! \param hdferr    \fortran_error
!!
!! See C API: @ref H5Pset_local_heap_size_hint()
!!
  SUBROUTINE h5pset_local_heap_size_hint_f(gcpl_id, size_hint, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: gcpl_id
    INTEGER(SIZE_T), INTENT(IN) :: size_hint
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_local_heap_size_hint(gcpl_id, size_hint) &
            BIND(C, NAME='H5Pset_local_heap_size_hint')
         IMPORT :: C_INT, HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: gcpl_id
         INTEGER(SIZE_T), VALUE :: size_hint
       END FUNCTION H5Pset_local_heap_size_hint
    END INTERFACE

    hdferr = INT(H5Pset_local_heap_size_hint(gcpl_id, size_hint))

  END SUBROUTINE h5pset_local_heap_size_hint_f

!>
!! \ingroup FH5P
!!
!! \brief Sets estimated number of links and length of link names in a group.
!!
!! \param gcpl_id         Group creation property list identifier.
!! \param est_num_entries Estimated number of links to be inserted into group.
!! \param est_name_len    Estimated average length of link names.
!! \param hdferr          \fortran_error
!!
!! See C API: @ref H5Pset_est_link_info()
!!
  SUBROUTINE h5pset_est_link_info_f(gcpl_id, est_num_entries, est_name_len, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: gcpl_id
    INTEGER, INTENT(IN) :: est_num_entries
    INTEGER, INTENT(IN) :: est_name_len
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_est_link_info(gcpl_id, est_num_entries, est_name_len) &
            BIND(C, NAME='H5Pset_est_link_info')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: gcpl_id
         INTEGER(C_INT), VALUE :: est_num_entries
         INTEGER(C_INT), VALUE :: est_name_len
       END FUNCTION H5Pset_est_link_info
    END INTERFACE

    hdferr = INT(H5Pset_est_link_info(gcpl_id, INT(est_num_entries, C_INT), INT(est_name_len, C_INT)))

  END SUBROUTINE h5pset_est_link_info_f

!>
!! \ingroup FH5P
!!
!! \brief Sets the parameters for conversion between compact and dense groups.
!!
!! \param gcpl_id     Group creation property list identifier.
!! \param max_compact Maximum number of attributes to be stored in compact storage.
!! \param min_dense   Minimum number of attributes to be stored in dense storage.
!! \param hdferr      \fortran_error
!!
!! See C API: @ref H5Pset_link_phase_change()
!!
SUBROUTINE h5pset_link_phase_change_f(gcpl_id, max_compact, min_dense, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: gcpl_id
    INTEGER, INTENT(IN) :: max_compact
    INTEGER, INTENT(IN) :: min_dense
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_link_phase_change(gcpl_id, max_compact, min_dense) &
            BIND(C, NAME='H5Pset_link_phase_change')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: gcpl_id
         INTEGER(C_INT), VALUE :: max_compact
         INTEGER(C_INT), VALUE :: min_dense
       END FUNCTION H5Pset_link_phase_change
    END INTERFACE

    hdferr = INT(H5Pset_link_phase_change(gcpl_id, INT(max_compact, C_INT), INT(min_dense, C_INT)))

  END SUBROUTINE h5pset_link_phase_change_f

!>
!! \ingroup FH5P
!!
!! \brief Sets up use of the direct I/O driver.
!!
!! \param fapl_id    File access property list identifier.
!! \param alignment  Required memory alignment boundary.
!! \param block_size File system block size.
!! \param cbuf_size  Copy buffer size.
!! \param hdferr     \fortran_error
!!
!! See C API: @ref H5Pset_fapl_direct()
!!
SUBROUTINE h5pset_fapl_direct_f(fapl_id, alignment, block_size, cbuf_size, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: fapl_id
    INTEGER(SIZE_T), INTENT(IN) :: alignment
    INTEGER(SIZE_T), INTENT(IN) :: block_size
    INTEGER(SIZE_T), INTENT(IN) :: cbuf_size
    INTEGER, INTENT(OUT) :: hdferr
#ifdef H5_HAVE_DIRECT
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_fapl_direct(fapl_id, alignment, block_size, cbuf_size) &
            BIND(C, NAME='H5Pset_fapl_direct')
         IMPORT :: C_INT, HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: fapl_id
         INTEGER(SIZE_T), VALUE :: alignment
         INTEGER(SIZE_T), VALUE :: block_size
         INTEGER(SIZE_T), VALUE :: cbuf_size
       END FUNCTION H5Pset_fapl_direct
    END INTERFACE

    hdferr = INT(H5Pset_fapl_direct(fapl_id, alignment, block_size, cbuf_size))
#else
    hdferr = -1
#endif

  END SUBROUTINE h5pset_fapl_direct_f

!>
!! \ingroup FH5P
!!
!! \brief Gets up use of the direct I/O driver.
!!
!! \param fapl_id    File access property list identifier.
!! \param alignment  Required memory alignment boundary.
!! \param block_size File system block size.
!! \param cbuf_size  Copy buffer size.
!! \param hdferr     \fortran_error
!!
!! See C API: @ref H5Pget_fapl_direct()
!!
  SUBROUTINE h5pget_fapl_direct_f(fapl_id, alignment, block_size, cbuf_size, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: fapl_id
    INTEGER(SIZE_T), INTENT(OUT) :: alignment
    INTEGER(SIZE_T), INTENT(OUT) :: block_size
    INTEGER(SIZE_T), INTENT(OUT) :: cbuf_size
    INTEGER, INTENT(OUT) :: hdferr
#ifdef H5_HAVE_DIRECT
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_fapl_direct(fapl_id, alignment, block_size, cbuf_size) &
            BIND(C, NAME='H5Pget_fapl_direct')
         IMPORT :: C_INT, HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: fapl_id
         INTEGER(SIZE_T) :: alignment
         INTEGER(SIZE_T) :: block_size
         INTEGER(SIZE_T) :: cbuf_size
       END FUNCTION H5Pget_fapl_direct
    END INTERFACE

    hdferr = INT(H5Pget_fapl_direct(fapl_id, alignment, block_size, cbuf_size))
#else
    hdferr = -1
#endif

  END SUBROUTINE h5pget_fapl_direct_f

!>
!! \ingroup FH5P
!!
!! \brief Sets attribute storage phase change thresholds.
!!
!! \param ocpl_id     Object (dataset or group) creation property list identifier.
!! \param max_compact Maximum number of attributes to be stored in compact storage, (Default: 8).
!! \param min_dense   Minimum number of attributes to be stored in dense storage, (Default: 6).
!! \param hdferr      \fortran_error
!!
!! See C API: @ref H5Pset_attr_phase_change()
!!
SUBROUTINE h5pset_attr_phase_change_f(ocpl_id, max_compact, min_dense, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: ocpl_id
    INTEGER, INTENT(IN) :: max_compact
    INTEGER, INTENT(IN) :: min_dense
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_attr_phase_change(ocpl_id, max_compact, min_dense) &
            BIND(C, NAME='H5Pset_attr_phase_change')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: ocpl_id
         INTEGER(C_INT), VALUE :: max_compact
         INTEGER(C_INT), VALUE :: min_dense
       END FUNCTION H5Pset_attr_phase_change
    END INTERFACE

    hdferr = INT(H5Pset_attr_phase_change(ocpl_id, INT(max_compact, C_INT), INT(min_dense, C_INT)))

  END SUBROUTINE h5pset_attr_phase_change_f

!>
!! \ingroup FH5P
!!
!! \brief Sets up the use of the N-Bit filter.
!!
!! \param plist_id Dataset creation property list identifier.
!! \param hdferr  \fortran_error
!!
!! See C API: @ref H5Pset_nbit()
!!
  SUBROUTINE h5pset_nbit_f(plist_id, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN)  :: plist_id
    INTEGER       , INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_nbit(plist_id) BIND(C, NAME='H5Pset_nbit')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: plist_id
       END FUNCTION H5Pset_nbit
    END INTERFACE

    hdferr = INT(H5Pset_nbit(plist_id))

  END SUBROUTINE h5pset_nbit_f

!>
!! \ingroup FH5P
!!
!! \brief Sets up the use of the scale-offset filter.
!!
!! \param plist_id     Dataset creation property list identifier.
!! \param scale_type   Flag indicating compression method. Valid values:
!!                     \li H5Z_SO_FLOAT_DSCALE_F
!!                     \li H5Z_SO_FLOAT_ESCALE_F
!!                     \li H5Z_SO_INT_F
!! \param scale_factor Parameter related to scale.
!! \param hdferr       \fortran_error
!!
!! See C API: @ref H5Pset_scaleoffset()
!!
  SUBROUTINE h5pset_scaleoffset_f(plist_id, scale_type, scale_factor, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN)  :: plist_id
    INTEGER       , INTENT(IN)  :: scale_type
    INTEGER       , INTENT(IN)  :: scale_factor
    INTEGER       , INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_scaleoffset(plist_id, scale_type, scale_factor) &
            BIND(C, NAME='H5Pset_scaleoffset')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: plist_id
         INTEGER(C_INT), VALUE :: scale_type
         INTEGER(C_INT), VALUE :: scale_factor
       END FUNCTION H5Pset_scaleoffset
    END INTERFACE

    hdferr = INT(H5Pset_scaleoffset(plist_id, INT(scale_type, C_INT), INT(scale_factor, C_INT)))

  END SUBROUTINE h5pset_scaleoffset_f

!>
!! \ingroup FH5P
!!
!! \brief Sets maximum number of soft or user-defined link traversals.
!!
!! \param lapl_id File access property list identifier.
!! \param nlinks  Maximum number of links to traverse.
!! \param hdferr  \fortran_error
!!
!! See C API: @ref H5Pset_nlinks()
!!
  SUBROUTINE h5pset_nlinks_f(lapl_id, nlinks, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: lapl_id
    INTEGER(SIZE_T), INTENT(IN) :: nlinks
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_nlinks(lapl_id, nlinks) BIND(C, NAME='H5Pset_nlinks')
         IMPORT :: C_INT, HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: lapl_id
         INTEGER(SIZE_T), VALUE :: nlinks
       END FUNCTION H5Pset_nlinks
    END INTERFACE

    hdferr = INT(H5Pset_nlinks(lapl_id, nlinks))

  END SUBROUTINE h5pset_nlinks_f

!>
!! \ingroup FH5P
!!
!! \brief Gets maximum number of soft or user-defined link traversals.
!!
!! \param lapl_id File access property list identifier.
!! \param nlinks  Maximum number of links to traverse.
!! \param hdferr  \fortran_error
!!
!! See C API: @ref H5Pget_nlinks()
!!
  SUBROUTINE h5pget_nlinks_f(lapl_id, nlinks, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: lapl_id
    INTEGER(SIZE_T), INTENT(OUT) :: nlinks
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_nlinks(lapl_id, nlinks) BIND(C, NAME='H5Pget_nlinks')
         IMPORT :: C_INT, HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: lapl_id
         INTEGER(SIZE_T) :: nlinks
       END FUNCTION H5Pget_nlinks
    END INTERFACE

    hdferr = INT(H5Pget_nlinks(lapl_id, nlinks))

  END SUBROUTINE h5pget_nlinks_f

!>
!! \ingroup FH5P
!!
!! \brief Determines whether property is set to enable creating missing intermediate groups.
!!
!! \param lcpl_id            Link creation property list identifier.
!! \param crt_intermed_group Specifying whether to create intermediate groups upon the creation of an object.
!! \param hdferr             \fortran_error
!!
!! See C API: @ref H5Pget_create_intermediate_group()
!!
  SUBROUTINE h5pget_create_inter_group_f(lcpl_id, crt_intermed_group, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: lcpl_id
    INTEGER, INTENT(OUT) :: crt_intermed_group
    INTEGER, INTENT(OUT) :: hdferr
    INTEGER(C_INT) :: c_crt_intermed_group

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_create_intermediate_group(lcpl_id, crt_intermed_group) &
            BIND(C, NAME='H5Pget_create_intermediate_group')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: lcpl_id
         INTEGER(C_INT) :: crt_intermed_group
       END FUNCTION H5Pget_create_intermediate_group
    END INTERFACE

    hdferr = INT(H5Pget_create_intermediate_group(lcpl_id, c_crt_intermed_group))
    IF(hdferr .LT. 0) RETURN

    crt_intermed_group = INT(c_crt_intermed_group)

  END SUBROUTINE h5pget_create_inter_group_f

!>
!! \ingroup FH5P
!!
!! \brief Set the number of objects in the meta data cache and the maximum number of chunks and bytes in the raw data chunk cache.
!!  Once set, these values will override the values in the file access
!!  property list.  Each of these values can be individually unset
!!  (or not set at all) by passing the macros:
!!    H5D_CHUNK_CACHE_NSLOTS_DFLT_F,
!!    H5D_CHUNK_CACHE_NBYTES_DFLT_F, and/or
!!    H5D_CHUNK_CACHE_W0_DFLT_F
!!    as appropriate.
!!
!!  The RDCC_W0 value should be between 0 and 1 inclusive and
!!  indicates how much chunks that have been fully read or fully
!!  written are favored for preemption.  A value of zero means
!!  fully read or written chunks are treated no differently than
!!  other chunks (the preemption is strictly LRU) while a value
!!  of one means fully read chunks are always preempted before
!!  other chunks.
!!
!! \param dapl_id     Dataset access property list identifier.
!! \param rdcc_nslots The number of chunk slots in the raw data chunk cache for this dataset.
!! \param rdcc_nbytes The total size of the raw data chunk cache for this dataset.
!! \param rdcc_w0     The chunk preemption policy for this dataset.
!! \param hdferr      \fortran_error
!!
!! See C API: @ref H5Pset_chunk_cache()
!!
  SUBROUTINE h5pset_chunk_cache_f(dapl_id, rdcc_nslots, rdcc_nbytes, rdcc_w0, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: dapl_id
    INTEGER(SIZE_T), INTENT(IN) :: rdcc_nslots
    INTEGER(SIZE_T), INTENT(IN) :: rdcc_nbytes
    REAL, INTENT(IN) :: rdcc_w0
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_chunk_cache(dapl_id, rdcc_nslots, rdcc_nbytes, rdcc_w0) &
            BIND(C, NAME='H5Pset_chunk_cache')
         IMPORT :: C_DOUBLE, C_INT, HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: dapl_id
         INTEGER(SIZE_T), VALUE :: rdcc_nslots
         INTEGER(SIZE_T), VALUE :: rdcc_nbytes
         REAL(C_DOUBLE), VALUE :: rdcc_w0
       END FUNCTION H5Pset_chunk_cache
    END INTERFACE

    hdferr = INT(H5Pset_chunk_cache(dapl_id, rdcc_nslots, rdcc_nbytes, REAL(rdcc_w0, C_DOUBLE)))

  END SUBROUTINE h5pset_chunk_cache_f

!>
!! \ingroup FH5P
!!
!! \brief Retrieves the raw data chunk cache parameters.
!!
!! \param dapl_id     Dataset access property list identifier.
!! \param rdcc_nslots Number of chunk slots in the raw data chunk cache hash table.
!! \param rdcc_nbytes Total size of the raw data chunk cache, in bytes.
!! \param rdcc_w0     Preemption policy.
!! \param hdferr      \fortran_error
!!
!! See C API: @ref H5Pget_chunk_cache()
!!
  SUBROUTINE h5pget_chunk_cache_f(dapl_id, rdcc_nslots, rdcc_nbytes, rdcc_w0, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: dapl_id
    INTEGER(SIZE_T), INTENT(OUT) :: rdcc_nslots
    INTEGER(SIZE_T), INTENT(OUT) :: rdcc_nbytes
    REAL, INTENT(OUT) :: rdcc_w0
    INTEGER, INTENT(OUT) :: hdferr
    REAL(C_DOUBLE) :: c_rdcc_w0

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_chunk_cache(dapl_id, rdcc_nslots, rdcc_nbytes, rdcc_w0) &
            BIND(C, NAME='H5Pget_chunk_cache')
         IMPORT :: C_DOUBLE, C_INT, HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: dapl_id
         INTEGER(SIZE_T) :: rdcc_nslots
         INTEGER(SIZE_T) :: rdcc_nbytes
         REAL(C_DOUBLE) :: rdcc_w0
       END FUNCTION H5Pget_chunk_cache
    END INTERFACE

    hdferr = INT(H5Pget_chunk_cache(dapl_id, rdcc_nslots, rdcc_nbytes, c_rdcc_w0))
    IF(hdferr .LT. 0) RETURN

    rdcc_w0 = REAL(c_rdcc_w0)

  END SUBROUTINE h5pget_chunk_cache_f

!>
!! \ingroup FH5P
!!
!! \brief Retrieves the append flush property values from the dataset access property list.
!!
!! \param dapl_id  Dataset access property list identifier.
!! \param ndims    Number of elements in boundary array (rank of dataset).
!! \param boundary Dimension sizes used to determine the boundary (HSIZE_T array of size ndims).
!! \param func     Retrieved user-defined callback function (TYPE(C_FUNPTR), optional).
!! \param udata    Retrieved user-defined data for callback (TYPE(C_PTR), optional).
!! \param hdferr   \fortran_error
!!
!! See C API: @ref H5Pget_append_flush()
!!
  SUBROUTINE h5pget_append_flush_f(dapl_id, ndims, boundary, hdferr, func, udata)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: dapl_id
    INTEGER, INTENT(IN) :: ndims
    INTEGER(HSIZE_T), DIMENSION(ndims), INTENT(OUT) :: boundary
    INTEGER, INTENT(OUT) :: hdferr
    TYPE(C_FUNPTR), OPTIONAL, INTENT(OUT) :: func
    TYPE(C_PTR), OPTIONAL, INTENT(OUT) :: udata

    TYPE(C_FUNPTR) :: func_default
    TYPE(C_PTR) :: udata_default

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_append_flush(dapl_id, ndims, boundary, func, udata) &
            BIND(C,NAME='H5Pget_append_flush')
         IMPORT :: C_INT, C_FUNPTR, C_PTR
         IMPORT :: HID_T, HSIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: dapl_id
         INTEGER(C_INT), VALUE :: ndims
         INTEGER(HSIZE_T), DIMENSION(*) :: boundary
         TYPE(C_FUNPTR) :: func
         TYPE(C_PTR) :: udata
       END FUNCTION H5Pget_append_flush
    END INTERFACE

    hdferr = INT(H5Pget_append_flush(dapl_id, INT(ndims, C_INT), boundary, func_default, udata_default))

    IF (PRESENT(func)) func = func_default
    IF (PRESENT(udata)) udata = udata_default

  END SUBROUTINE h5pget_append_flush_f

!>
!! \ingroup FH5P
!!
!! \brief Sets the append flush property values for a dataset access property list
!!
!! \param dapl_id    Dataset access property list identifier
!! \param ndims      Number of elements in boundary array
!! \param boundary   Array of dimension sizes for boundary
!! \param hdferr     \fortran_error
!! \param func       User-defined callback function
!! \param udata      User-defined input data for callback
!!
!! See C API: @ref H5Pset_append_flush()
!!
  SUBROUTINE h5pset_append_flush_f(dapl_id, ndims, boundary, hdferr, func, udata)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: dapl_id
    INTEGER, INTENT(IN) :: ndims
    INTEGER(HSIZE_T), DIMENSION(ndims), INTENT(IN) :: boundary
    INTEGER, INTENT(OUT) :: hdferr
    TYPE(C_FUNPTR), OPTIONAL, INTENT(IN) :: func
    TYPE(C_PTR), OPTIONAL, INTENT(IN) :: udata

    TYPE(C_FUNPTR) :: func_default
    TYPE(C_PTR) :: udata_default

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_append_flush(dapl_id, ndims, boundary, func, udata) &
            BIND(C,NAME='H5Pset_append_flush')
         IMPORT :: C_INT, C_FUNPTR, C_PTR
         IMPORT :: HID_T, HSIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: dapl_id
         INTEGER(C_INT), VALUE :: ndims
         INTEGER(HSIZE_T), DIMENSION(*) :: boundary
         TYPE(C_FUNPTR), VALUE :: func
         TYPE(C_PTR), VALUE :: udata
       END FUNCTION H5Pset_append_flush
    END INTERFACE

    ! Set defaults for optional parameters
    func_default = C_NULL_FUNPTR
    udata_default = C_NULL_PTR

    IF (PRESENT(func)) func_default = func
    IF (PRESENT(udata)) udata_default = udata

    hdferr = INT(H5Pset_append_flush(dapl_id, INT(ndims, C_INT), boundary, func_default, udata_default))

  END SUBROUTINE h5pset_append_flush_f

!>
!! \ingroup FH5P
!!
!! \brief Retrieves the flag for whether to use/not use a spatial tree
!! during mapping operations on a Virtual Dataset. The default value is true.
!!
!! Use of a spatial tree will accelerate the process of searching through mappings
!! to determine which contain intersections with the user's selection region.
!! With the tree disabled, all mappings will simply be iterated through and
!! checked directly.
!!
!! Certain workflows may find that tree creation overhead outweighs the time saved
!! on reads. In this case, disabling this property will lead to a performance improvement,
!! though it is expected that almost all cases will benefit from the tree on net.
!!
!! \param dapl_id  Target dataset access property list identifier.
!! \param use_tree Value of the setting.
!! \param hdferr   \fortran_error
!!
!! See C API: @ref H5Pget_virtual_spatial_tree()
!!
  SUBROUTINE h5pget_virtual_spatial_tree_f(dapl_id, use_tree, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T) , INTENT(IN)              :: dapl_id
    LOGICAL        , INTENT(OUT)             :: use_tree
    INTEGER        , INTENT(OUT)             :: hdferr
    LOGICAL(C_BOOL) :: c_use_tree

    INTERFACE
        INTEGER(C_INT) FUNCTION H5Pget_virtual_spatial_tree_c(dapl_id, use_tree) &
             BIND(C, NAME='H5Pget_virtual_spatial_tree')
          IMPORT :: C_INT, HID_T, C_BOOL
          IMPLICIT NONE
          INTEGER(HID_T), INTENT(IN), VALUE :: dapl_id
          LOGICAL(C_BOOL), INTENT(OUT) :: use_tree
        END FUNCTION H5Pget_virtual_spatial_tree_c
    END INTERFACE

    hdferr = INT(H5Pget_virtual_spatial_tree_c(dapl_id, c_use_tree))

    ! Transfer value of C C_BOOL type to Fortran LOGICAL
    use_tree = c_use_tree

    END SUBROUTINE h5pget_virtual_spatial_tree_f

!>
!! \ingroup FH5P
!!
!! \brief Sets the dapl to use/not use a spatial tree
!! during mapping operations on a Virtual Dataset. The default value is true.
!!
!! Use of a spatial tree will accelerate the process of searching through mappings
!! to determine which contain intersections with the user's selection region.
!! With the tree disabled, all mappings will simply be iterated through and
!! checked directly.
!!
!! Certain workflows may find that tree creation overhead outweighs the time saved
!! on reads. In this case, disabling this property will lead to a performance improvement,
!! though it is expected that almost all cases will benefit from the tree on net.
!!
!! \param dapl_id  Target dataset access property list identifier.
!! \param use_tree Value of the setting.
!! \param hdferr   \fortran_error
!!
!! See C API: @ref H5Pset_virtual_spatial_tree()
!!
  SUBROUTINE h5pset_virtual_spatial_tree_f(dapl_id, use_tree, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T) , INTENT(IN)              :: dapl_id
    LOGICAL        , INTENT(IN)              :: use_tree
    INTEGER        , INTENT(OUT)             :: hdferr
    LOGICAL(C_BOOL) :: c_use_tree

    INTERFACE
        INTEGER FUNCTION h5pset_virtual_spatial_tree_c(dapl_id, use_tree) &
             BIND(C, NAME='H5Pset_virtual_spatial_tree')
          IMPORT :: HID_T, C_BOOL
          IMPLICIT NONE
          INTEGER(HID_T), INTENT(IN), VALUE :: dapl_id
          LOGICAL(C_BOOL), INTENT(IN), VALUE :: use_tree
        END FUNCTION h5pset_virtual_spatial_tree_c
    END INTERFACE

    ! Transfer value of Fortran LOGICAL to C C_BOOL type
    c_use_tree = HD5c_bool(use_tree)

    hdferr = INT(h5pset_virtual_spatial_tree_c(dapl_id, c_use_tree))

  END SUBROUTINE h5pset_virtual_spatial_tree_f

#ifdef H5_DOXYGEN
!>
!! \ingroup FH5P
!!
!! \brief Sets fill value for a dataset creation property list
!!
!! \attention  \fortran_approved
!!
!! \param prp_id    Property list identifier.
!! \param type_id   Datatype identifier of fill value datatype (in memory).
!! \param fillvalue Fillvalue.
!! \param hdferr    \fortran_error
!!
!! See C API: @ref H5Pset_fill_value()
!!
  SUBROUTINE h5pset_fill_value_f(prp_id, type_id, fillvalue, hdferr)
    INTEGER(HID_T), INTENT(IN)  :: prp_id
    INTEGER(HID_T), INTENT(IN)  :: type_id
    TYPE(C_PTR)   , INTENT(IN)  :: fillvalue
    INTEGER       , INTENT(OUT) :: hdferr
  END SUBROUTINE h5pset_fill_value_f

!>
!! \ingroup FH5P
!!
!! \brief Gets fill value for a dataset creation property list
!!
!! \attention  \fortran_approved
!!
!! \param prp_id    Property list identifier.
!! \param type_id   Datatype identifier of fill value datatype (in memory).
!! \param fillvalue Fillvalue.
!! \param hdferr    \fortran_error
!!
!! See C API: @ref H5Pget_fill_value()
!!
  SUBROUTINE h5pget_fill_value_f(prp_id, type_id, fillvalue, hdferr)
    INTEGER(HID_T), INTENT(IN)  :: prp_id
    INTEGER(HID_T), INTENT(IN)  :: type_id
    TYPE(C_PTR)   , INTENT(IN)  :: fillvalue
    INTEGER       , INTENT(OUT) :: hdferr
  END SUBROUTINE h5pget_fill_value_f

!>
!! \ingroup FH5P
!!
!! \brief Sets fill value for a dataset creation property list
!!
!! \attention  \fortran_obsolete
!!
!! \param prp_id    Property list identifier.
!! \param type_id   Datatype identifier of fill value datatype (in memory).
!! \param fillvalue Fillvalue.
!! \param hdferr    \fortran_error
!!
!! See C API: @ref H5Pset_fill_value()
!!
  SUBROUTINE h5pset_fill_value_f(prp_id, type_id, fillvalue, hdferr)
    INTEGER(HID_T), INTENT(IN)  :: prp_id
    INTEGER(HID_T), INTENT(IN)  :: type_id
    TYPE(TYPE)    , INTENT(IN)  :: fillvalue
    INTEGER       , INTENT(OUT) :: hdferr
  END SUBROUTINE h5pset_fill_value_f

!>
!! \ingroup FH5P
!!
!! \brief Gets fill value for a dataset creation property list.
!!
!! \attention  \fortran_obsolete
!!
!! \param prp_id    Property list identifier.
!! \param type_id   Datatype identifier of fill value datatype (in memory).
!! \param fillvalue Fillvalue.
!! \param hdferr    \fortran_error
!!
!! See C API: @ref H5Pget_fill_value()
!!
  SUBROUTINE h5pget_fill_value_f(prp_id, type_id, fillvalue, hdferr)
    INTEGER(HID_T), INTENT(IN)  :: prp_id
    INTEGER(HID_T), INTENT(IN)  :: type_id
    TYPE(TYPE)    , INTENT(OUT) :: fillvalue
    INTEGER       , INTENT(OUT) :: hdferr
  END SUBROUTINE h5pget_fill_value_f

!>
!! \ingroup FH5P
!!
!! \brief Sets a property list value.
!!
!! \attention  \fortran_approved
!!
!! \param prp_id Property list identifier to modify.
!! \param name   Name of property to modify.
!! \param value  Pointer to value to set the property to.
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pset()
!!
  SUBROUTINE h5pset_f(prp_id, name, value, hdferr)
    INTEGER(HID_T)  , INTENT(IN)  :: prp_id
    CHARACTER(LEN=*), INTENT(IN)  :: name
    TYPE(C_PTR)     , INTENT(IN)  :: value
    INTEGER         , INTENT(OUT) :: hdferr
  END SUBROUTINE h5pset_f

!>
!! \ingroup FH5P
!!
!! \brief Sets a property list value.
!!
!! \attention  \fortran_obsolete
!!
!! \param prp_id Property list identifier to modify.
!! \param name   Name of property to modify.
!! \param value  Property value, supported types are:
!!               \li INTEGER
!!               \li REAL
!!               \li DOUBLE PRECISION
!!               \li CHARACTER(LEN=*)
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pset()
!!
  SUBROUTINE h5pset_f(prp_id, name, value, hdferr)
    INTEGER(HID_T)  , INTENT(IN)  :: prp_id
    CHARACTER(LEN=*), INTENT(IN)  :: name
    INTEGER         , INTENT(IN)  :: value
    INTEGER         , INTENT(OUT) :: hdferr
  END SUBROUTINE h5pset_f
!>
!! \ingroup FH5P
!!
!! \brief Queries the value of a property.
!!
!! \attention  \fortran_approved
!!
!! \param prp_id Property list identifier to modify.
!! \param name   Name of property to get.
!! \param value  Pointer to a location to which to copy the value of of the property.
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pget()
!!
  SUBROUTINE h5pget_f(prp_id, name, value, hdferr)
    INTEGER(HID_T)  , INTENT(IN)  :: prp_id
    CHARACTER(LEN=*), INTENT(IN)  :: name
    TYPE(C_PTR)     , INTENT(IN)  :: value
    INTEGER         , INTENT(OUT) :: hdferr
  END SUBROUTINE h5pget_f

!>
!! \ingroup FH5P
!!
!! \brief Queries the value of a property.
!!
!! \attention  \fortran_obsolete
!!
!! \param prp_id Property list identifier to modify.
!! \param name   Name of property to get.
!! \param value  Property value, supported types are:
!!               \li INTEGER
!!               \li REAL
!!               \li DOUBLE PRECISION
!!               \li CHARACTER(LEN=*)
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pget()
!!
  SUBROUTINE h5pget_f(prp_id, name, value, hdferr)
    INTEGER(HID_T)  , INTENT(IN)  :: prp_id
    CHARACTER(LEN=*), INTENT(IN)  :: name
    INTEGER         , INTENT(OUT) :: value
    INTEGER         , INTENT(OUT) :: hdferr
  END SUBROUTINE h5pget_f
!>
!! \ingroup FH5P
!!
!! \brief Registers a permanent property with a property list class.
!!
!! \attention  \fortran_approved
!!
!! \param class Property list class identifier.
!! \param name  Name of property to register.
!! \param size  Size of the property value.
!! \param value Pointer to value to set the property to.
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pregister2()
!!
  SUBROUTINE h5pregister_f(class, name, size, value, hdferr)
    INTEGER(HID_T)  , INTENT(IN)  :: class
    CHARACTER(LEN=*), INTENT(IN)  :: name
    INTEGER(SIZE_T) , INTENT(IN)  :: size
    TYPE(C_PTR)     , INTENT(IN)  :: value
    INTEGER         , INTENT(OUT) :: hdferr
  END SUBROUTINE h5pregister_f
!>
!! \ingroup FH5P
!!
!! \brief Registers a permanent property with a property list class.
!!
!! \attention  \fortran_obsolete
!!
!! \param class Property list class identifier.
!! \param name  Name of property to register.
!! \param size  Size of the property value.
!! \param value Property value, supported types are:
!!              \li INTEGER
!!              \li REAL
!!              \li DOUBLE PRECISION
!!              \li CHARACTER(LEN=*)
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pregister2()
!!
  SUBROUTINE h5pregister_f(class, name, size, value, hdferr)
    INTEGER(HID_T)  , INTENT(IN)  :: class
    CHARACTER(LEN=*), INTENT(IN)  :: name
    INTEGER(SIZE_T) , INTENT(IN)  :: size
    TYPE(TYPE)      , INTENT(IN)  :: value
    INTEGER         , INTENT(OUT) :: hdferr
  END SUBROUTINE h5pregister_f

!>
!! \ingroup FH5P
!!
!! \brief Registers a temporary property with a property list class.
!!
!! \attention  \fortran_approved
!!
!! \param plist  Property list class identifier.
!! \param name   Name of property to insert.
!! \param size   Size of the property value.
!! \param value  Pointer to new value pointer for the property being modified.
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pinsert2()
!!
  SUBROUTINE h5pinsert_f(plist, name, size, value, hdferr)
    INTEGER(HID_T)  , INTENT(IN)  :: plist
    CHARACTER(LEN=*), INTENT(IN)  :: name
    INTEGER(SIZE_T) , INTENT(IN)  :: size
    TYPE(C_PTR)     , INTENT(IN)  :: value
    INTEGER         , INTENT(OUT) :: hdferr
  END SUBROUTINE h5pinsert_f

!>
!! \ingroup FH5P
!!
!! \brief Registers a temporary property with a property list class.
!!
!! \attention  \fortran_obsolete
!!
!! \param plist  Property list class identifier.
!! \param name   Name of property to insert.
!! \param size   Size of the property value.
!! \param value  Property value, supported types are:
!!               \li INTEGER
!!               \li REAL
!!               \li DOUBLE PRECISION
!!               \li CHARACTER(LEN=*)
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pinsert2()
!!
  SUBROUTINE h5pinsert_f(plist, name, size, value, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T)  , INTENT(IN)  :: plist
    CHARACTER(LEN=*), INTENT(IN)  :: name
    INTEGER(SIZE_T) , INTENT(IN)  :: size
    TYPE(TYPE)      , INTENT(IN)  :: value
    INTEGER         , INTENT(OUT) :: hdferr
  END SUBROUTINE h5pinsert_f

#else

  SUBROUTINE h5pset_fill_value_integer(prp_id, type_id, fillvalue, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER(HID_T), INTENT(IN) :: type_id
    INTEGER, INTENT(IN), TARGET :: fillvalue
    INTEGER, INTENT(OUT) :: hdferr

    TYPE(C_PTR) :: f_ptr ! C address

    f_ptr = C_LOC(fillvalue)

    hdferr = INT(H5Pset_fill_value(prp_id, type_id, f_ptr))

  END SUBROUTINE h5pset_fill_value_integer

  SUBROUTINE h5pget_fill_value_integer(prp_id, type_id, fillvalue, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER(HID_T), INTENT(IN) :: type_id
    INTEGER, INTENT(OUT), TARGET :: fillvalue
    INTEGER, INTENT(OUT) :: hdferr
    TYPE(C_PTR) :: f_ptr                      ! C address

    f_ptr = C_LOC(fillvalue)

    hdferr = INT(H5Pget_fill_value(prp_id, type_id, f_ptr))

  END SUBROUTINE h5pget_fill_value_integer

  SUBROUTINE h5pset_fill_value_char(prp_id, type_id, fillvalue, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER(HID_T), INTENT(IN) :: type_id
    CHARACTER(LEN=1), INTENT(IN), TARGET :: fillvalue
    INTEGER, INTENT(OUT) :: hdferr
    TYPE(C_PTR) :: f_ptr                       ! C address

    f_ptr = C_LOC(fillvalue(1:1))
    hdferr = INT(H5Pset_fill_value(prp_id, type_id, f_ptr))

  END SUBROUTINE h5pset_fill_value_char

  SUBROUTINE h5pget_fill_value_char(prp_id, type_id, fillvalue, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER(HID_T), INTENT(IN) :: type_id
    CHARACTER(LEN=*), INTENT(OUT) :: fillvalue
    INTEGER, INTENT(OUT) :: hdferr

    INTEGER :: i
    CHARACTER(LEN=1), ALLOCATABLE, DIMENSION(:), TARGET :: chr
    INTEGER :: chr_len

    TYPE(C_PTR) :: f_ptr ! C address
    ! To resolve Issue #1 outlined in the preamble of this file we
    ! need to pack the character string into an array.

    chr_len = LEN(fillvalue(1:1))
    ALLOCATE(chr(1:chr_len), STAT=hdferr)
    IF (hdferr .NE. 0) THEN
       hdferr = -1
       RETURN
    ENDIF

    f_ptr = C_LOC(chr(1)(1:1))

    hdferr = INT(H5Pget_fill_value(prp_id, type_id, f_ptr))

    DO i = 1, chr_len
       fillvalue(i:i) = chr(i)
    ENDDO
    DEALLOCATE(chr)

  END SUBROUTINE h5pget_fill_value_char

  SUBROUTINE h5pset_fill_value_ptr(prp_id, type_id, fillvalue, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER(HID_T), INTENT(IN) :: type_id
    TYPE(C_PTR)                :: fillvalue
    INTEGER, INTENT(OUT)       :: hdferr

    hdferr = INT(H5Pset_fill_value(prp_id, type_id, fillvalue))

  END SUBROUTINE h5pset_fill_value_ptr

  SUBROUTINE h5pget_fill_value_ptr(prp_id, type_id, fillvalue, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN)  :: prp_id
    INTEGER(HID_T), INTENT(IN)  :: type_id
    TYPE(C_PTR)                 :: fillvalue
    INTEGER       , INTENT(OUT) :: hdferr

    hdferr = INT(H5Pget_fill_value(prp_id, type_id, fillvalue))

  END SUBROUTINE h5pget_fill_value_ptr

  SUBROUTINE h5pset_integer(prp_id, name, value, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    CHARACTER(LEN=*), INTENT(IN) :: name
    INTEGER,   INTENT(IN), TARGET :: value
    INTEGER, INTENT(OUT) :: hdferr

    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(value)

    hdferr = INT(H5Pset(prp_id, TRIM(name)//C_NULL_CHAR, f_ptr))

  END SUBROUTINE h5pset_integer

  SUBROUTINE h5pset_char(prp_id, name, value, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    CHARACTER(LEN=*), INTENT(IN) :: name
    CHARACTER(LEN=*),   INTENT(IN) :: value
    INTEGER, INTENT(OUT) :: hdferr

    INTEGER :: i
    CHARACTER(LEN=1), ALLOCATABLE, DIMENSION(:), TARGET :: chr
    INTEGER :: chr_len

    TYPE(C_PTR) :: f_ptr
    ! To resolve Issue #1 outlined in the preamble of this file we
    ! need to pack the character string into an array.

    chr_len = LEN(value)
    ALLOCATE(chr(1:chr_len), STAT=hdferr)
    IF (hdferr .NE. 0) THEN
       hdferr = -1
       RETURN
    ENDIF

    DO i = 1, chr_len
       chr(i) = value(i:i)
    ENDDO

    f_ptr = C_LOC(chr(1)(1:1))

    hdferr = INT(H5Pset(prp_id, TRIM(name)//C_NULL_CHAR, f_ptr))

    DEALLOCATE(chr)

  END SUBROUTINE h5pset_char

! \brief Queries the value of a property.
!
! \param prp_id Property list identifier to modify.
! \param name   Name of property to get.
! \param value  Property value, supported types are:
!               \li INTEGER
!               \li REAL
!               \li DOUBLE PRECISION
!               \li CHARACTER(LEN=*)
! \param hdferr \fortran_error
!
  SUBROUTINE h5pget_integer(prp_id, name, value, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    CHARACTER(LEN=*), INTENT(IN) :: name
    INTEGER,   INTENT(OUT), TARGET :: value
    INTEGER, INTENT(OUT) :: hdferr
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(value)

    hdferr = INT(H5Pget(prp_id, TRIM(name)//C_NULL_CHAR, f_ptr))

  END SUBROUTINE h5pget_integer

  SUBROUTINE h5pget_char(prp_id, name, value, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    CHARACTER(LEN=*), INTENT(IN) :: name
    CHARACTER(LEN=*), INTENT(OUT) :: value
    INTEGER, INTENT(OUT) :: hdferr

    INTEGER :: i
    CHARACTER(LEN=1), ALLOCATABLE, DIMENSION(:), TARGET :: chr
    INTEGER :: chr_len
    TYPE(C_PTR) :: f_ptr

    chr_len = LEN(value)
    ALLOCATE(chr(1:chr_len), STAT=hdferr)
    IF (hdferr .NE. 0) THEN
       hdferr = -1
       RETURN
    ENDIF
    f_ptr = C_LOC(chr(1)(1:1))

    hdferr = INT(H5Pget(prp_id, TRIM(name)//C_NULL_CHAR, f_ptr))

    DO i = 1, chr_len
       value(i:i) = chr(i)
    ENDDO

    DEALLOCATE(chr)

  END SUBROUTINE h5pget_char

! \brief Sets a property list value
!
! \param prp_id Property list identifier to modify.
! \param name   Name of property to modify.
! \param value  Pointer to value to set the property to.
! \param hdferr \fortran_error
!
  SUBROUTINE h5pset_ptr(prp_id, name, value, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    CHARACTER(LEN=*), INTENT(IN) :: name
    TYPE(C_PTR), INTENT(IN) :: value
    INTEGER, INTENT(OUT) :: hdferr

    hdferr = INT(H5Pset(prp_id, TRIM(name)//C_NULL_CHAR, value))

  END SUBROUTINE h5pset_ptr

! \brief Queries the value of a property.
!
! \param prp_id Property list identifier to modify.
! \param name   Name of property to get.
! \param value  Pointer to a location to which to copy the value of of the property.
! \param hdferr \fortran_error
!
  SUBROUTINE h5pget_ptr(prp_id, name, value, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    CHARACTER(LEN=*), INTENT(IN) :: name
    TYPE(C_PTR), INTENT(IN) :: value
    INTEGER, INTENT(OUT) :: hdferr

    hdferr = INT(H5Pget(prp_id, TRIM(name)//C_NULL_CHAR, value))

  END SUBROUTINE h5pget_ptr

  SUBROUTINE h5pregister_integer(class, name, size, value, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: class
    CHARACTER(LEN=*), INTENT(IN) :: name
    INTEGER(SIZE_T), INTENT(IN) :: size
    INTEGER,   INTENT(IN), TARGET :: value
    INTEGER, INTENT(OUT) :: hdferr
    TYPE(C_PTR) :: f_ptr

    f_ptr = C_LOC(value)

    hdferr = INT(H5Pregister2(class, TRIM(name)//C_NULL_CHAR, size, f_ptr, &
         C_NULL_FUNPTR, C_NULL_FUNPTR, C_NULL_FUNPTR, C_NULL_FUNPTR, C_NULL_FUNPTR, C_NULL_FUNPTR, C_NULL_FUNPTR))

  END SUBROUTINE h5pregister_integer

  SUBROUTINE h5pregister_char(class, name, size, value, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: class
    CHARACTER(LEN=*), INTENT(IN) :: name
    INTEGER(SIZE_T), INTENT(IN) :: size
    CHARACTER(LEN=*),   INTENT(IN) :: value
    INTEGER, INTENT(OUT) :: hdferr

    INTEGER :: i
    CHARACTER(LEN=1), ALLOCATABLE, DIMENSION(:), TARGET :: chr
    INTEGER :: chr_len

    TYPE(C_PTR) :: f_ptr
    ! To resolve Issue #1 outlined in the preamble of this file we
    ! need to pack the character string into an array.

    chr_len = LEN(value)
    ALLOCATE(chr(1:chr_len), STAT=hdferr)
    IF (hdferr .NE. 0) THEN
       hdferr = -1
       RETURN
    ENDIF

    DO i = 1, chr_len
       chr(i) = value(i:i)
    ENDDO

    f_ptr = C_LOC(chr(1)(1:1))

    hdferr = INT(H5Pregister2(class, TRIM(name)//C_NULL_CHAR, size, f_ptr, &
         C_NULL_FUNPTR, C_NULL_FUNPTR, C_NULL_FUNPTR, C_NULL_FUNPTR, C_NULL_FUNPTR, C_NULL_FUNPTR, C_NULL_FUNPTR))
    DEALLOCATE(chr)
  END SUBROUTINE h5pregister_char

  SUBROUTINE h5pregister_ptr(class, name, size, value, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: class
    CHARACTER(LEN=*), INTENT(IN) :: name
    INTEGER(SIZE_T), INTENT(IN) :: size
    TYPE(C_PTR), INTENT(IN) :: value
    INTEGER, INTENT(OUT) :: hdferr

    hdferr = INT(H5Pregister2(class, TRIM(name)//C_NULL_CHAR, size, value, &
         C_NULL_FUNPTR, C_NULL_FUNPTR, C_NULL_FUNPTR, C_NULL_FUNPTR, C_NULL_FUNPTR, C_NULL_FUNPTR, C_NULL_FUNPTR))
  END SUBROUTINE h5pregister_ptr

  SUBROUTINE h5pinsert_integer(plist, name, size, value, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: plist
    CHARACTER(LEN=*), INTENT(IN) :: name
    INTEGER(SIZE_T), INTENT(IN) :: size
    INTEGER,   INTENT(IN), TARGET :: value
    INTEGER, INTENT(OUT) :: hdferr
    TYPE(c_ptr) :: f_ptr

    f_ptr = c_loc(value)

    hdferr = INT(H5Pinsert2(plist, TRIM(name)//C_NULL_CHAR, size, f_ptr, &
         C_NULL_FUNPTR, C_NULL_FUNPTR, C_NULL_FUNPTR, C_NULL_FUNPTR, C_NULL_FUNPTR, C_NULL_FUNPTR))
  END SUBROUTINE h5pinsert_integer

  SUBROUTINE h5pinsert_char(plist, name, size, value, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: plist
    CHARACTER(LEN=*), INTENT(IN) :: name
    INTEGER(SIZE_T), INTENT(IN) :: size
    CHARACTER(LEN=*),   INTENT(IN) :: value
    INTEGER, INTENT(OUT) :: hdferr

    INTEGER :: i
    CHARACTER(LEN=1), ALLOCATABLE, DIMENSION(:), TARGET :: chr
    INTEGER :: chr_len

    TYPE(c_ptr) :: f_ptr
    ! To resolve Issue #1 outlined in the preamble of this file we
    ! need to pack the character string into an array.

    chr_len = LEN(value)
    ALLOCATE(chr(1:chr_len), STAT=hdferr)
    IF (hdferr .NE. 0) THEN
       hdferr = -1
       RETURN
    ENDIF

    DO i = 1, chr_len
       chr(i) = value(i:i)
    ENDDO

    f_ptr = C_LOC(chr(1)(1:1))

    hdferr = INT(H5Pinsert2(plist, TRIM(name)//C_NULL_CHAR, size, f_ptr, &
         C_NULL_FUNPTR, C_NULL_FUNPTR, C_NULL_FUNPTR, C_NULL_FUNPTR, C_NULL_FUNPTR, C_NULL_FUNPTR))

    DEALLOCATE(chr)

  END SUBROUTINE h5pinsert_char

  SUBROUTINE h5pinsert_ptr(plist, name, size, value, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: plist
    CHARACTER(LEN=*), INTENT(IN) :: name
    INTEGER(SIZE_T), INTENT(IN) :: size
    TYPE(c_ptr),   INTENT(IN) :: value
    INTEGER, INTENT(OUT) :: hdferr

    hdferr = INT(H5Pinsert2(plist, TRIM(name)//C_NULL_CHAR, size, value, &
         C_NULL_FUNPTR, C_NULL_FUNPTR, C_NULL_FUNPTR, C_NULL_FUNPTR, C_NULL_FUNPTR, C_NULL_FUNPTR))
  END SUBROUTINE h5pinsert_ptr

#endif

!>
!! \ingroup FH5P
!!
!! \brief Create a new property list class
!!
!! \param parent     Parent property list class identifier. Possible values include:
!!                   \li H5P_ROOT_F
!!                   \li H5P_FILE_CREATE_F
!!                   \li H5P_FILE_ACCESS_F
!!                   \li H5P_DATASET_CREATE_F
!!                   \li H5P_DATASET_XFER_F
!!                   \li H5P_FILE_MOUNT_F
!! \param name        Name of property to create.
!! \param class       Property list class identifier.
!! \param hdferr      \fortran_error
!! \param create      (H5P_cls_create_func_t) - Callback routine called when a property list is created.
!! \param create_data User pointer to any class creation information needed.
!! \param copy        (H5P_cls_copy_func_t)   - Callback routine called when a property list is copied.
!! \param copy_data   User pointer to any class copy information needed.
!! \param close       (H5P_cls_close_func_t)  - Callback routine called when a property list is being closed.
!! \param close_data  User pointer to any class close information needed.
!!
!! See C API: @ref H5Pcreate_class()
!!
  SUBROUTINE h5pcreate_class_f(parent, name, class, hdferr, create, create_data, &
       copy, copy_data, close, close_data)
    IMPLICIT NONE
    INTEGER(HID_T)  , INTENT(IN)  :: parent
    CHARACTER(LEN=*), INTENT(IN)  :: name
    INTEGER(HID_T)  , INTENT(OUT) :: class
    INTEGER         , INTENT(OUT) :: hdferr
    TYPE(C_PTR)     , OPTIONAL, INTENT(IN) :: create_data, copy_data, close_data
    TYPE(C_FUNPTR)  , OPTIONAL, INTENT(IN) :: create, copy, close
    TYPE(C_PTR)    :: create_data_default, copy_data_default, close_data_default
    TYPE(C_FUNPTR) :: create_default, copy_default, close_default

    CHARACTER(LEN=LEN_TRIM(name)+1,KIND=C_CHAR) :: c_name

    INTERFACE
       INTEGER(HID_T) FUNCTION H5Pcreate_class(parent, name, &
            create, create_data, copy, copy_data, close, close_data) &
            BIND(C, NAME='H5Pcreate_class')
         IMPORT :: C_CHAR, C_PTR, C_FUNPTR
         IMPORT :: HID_T
         INTEGER(HID_T), VALUE :: parent
         CHARACTER(KIND=C_CHAR), DIMENSION(*) :: name
         TYPE(C_PTR), VALUE    :: create_data, copy_data, close_data
         TYPE(C_FUNPTR), VALUE  :: create, copy, close
       END FUNCTION H5Pcreate_class
    END INTERFACE

    c_name = TRIM(name)//C_NULL_CHAR

    create_default = C_NULL_FUNPTR
    create_data_default = C_NULL_PTR
    copy_default = C_NULL_FUNPTR
    copy_data_default = C_NULL_PTR
    close_default = C_NULL_FUNPTR
    close_data_default = C_NULL_PTR

    IF(PRESENT(create)) create_default = create
    IF(PRESENT(create_data)) create_data_default = create_data
    IF(PRESENT(copy)) copy_default = copy
    IF(PRESENT(copy_data)) copy_data_default = copy_data
    IF(PRESENT(close)) close_default = close
    IF(PRESENT(close_data)) close_data_default = close_data

    class = H5Pcreate_class(parent, c_name, &
         create_default, create_data_default, &
         copy_default, copy_data_default, &
         close_default, close_data_default)

    hdferr = 0
    IF(class.LT.0) hdferr = -1

  END SUBROUTINE h5pcreate_class_f

!>
!! \ingroup FH5P
!!
!! \brief Sets an initial file image in a memory buffer.
!!
!! \param fapl_id File access property list identifier.
!! \param buf_ptr Pointer to the initial file image, or C_NULL_PTR if no initial file image is desired.
!! \param buf_len Size of the supplied buffer, or 0 (zero) if no initial image is desired.
!! \param hdferr  \fortran_error
!!
!! See C API: @ref H5Pset_file_image()
!!
  SUBROUTINE h5pset_file_image_f(fapl_id, buf_ptr, buf_len, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T) , INTENT(IN)  :: fapl_id
    TYPE(C_PTR)    , INTENT(IN)  :: buf_ptr
    INTEGER(SIZE_T), INTENT(IN)  :: buf_len
    INTEGER        , INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_file_image(fapl_id, buf_ptr, buf_len) BIND(C, NAME='H5Pset_file_image')
         IMPORT :: C_INT, C_PTR, HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: fapl_id
         TYPE(C_PTR), VALUE :: buf_ptr
         INTEGER(SIZE_T), VALUE :: buf_len
       END FUNCTION H5Pset_file_image
    END INTERFACE

    hdferr = INT(H5Pset_file_image(fapl_id, buf_ptr, buf_len))

  END SUBROUTINE h5pset_file_image_f
!>
!! \ingroup FH5P
!!
!! \brief Retrieves a copy of the file image designated as the initial content and structure of a file.
!!
!! \param fapl_id     File access property list identifier.
!! \param buf_ptr     Will hold either a C_NULL_PTR or a scalar of type c_loc. If buf_ptr is not C_NULL_PTR, on successful
!!                    return, buf_ptr shall contain a C pointer to a copy of the initial image provided in the last call to
!!                    H5Pset_file_image_f for the supplied fapl_id, or buf_ptr shall contain a C_NULL_PTR if there is no
!!                    initial image set.
!! \param buf_len_ptr Contains the value of the buffer parameter for the initial image in the supplied fapl_id. The value
!!                    will be 0 if no initial image is set.
!! \param hdferr      \fortran_error
!!
!! See C API: @ref H5Pget_file_image()
!!
  SUBROUTINE h5pget_file_image_f(fapl_id, buf_ptr, buf_len_ptr, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T) , INTENT(IN)               :: fapl_id
    TYPE(C_PTR)    , INTENT(IN), DIMENSION(*) :: buf_ptr
    INTEGER(SIZE_T), INTENT(OUT)              :: buf_len_ptr
    INTEGER        , INTENT(OUT)              :: hdferr
    TYPE(C_PTR) :: c_buf
    INTEGER(SIZE_T) :: c_len
    INTEGER(C_INT8_T), DIMENSION(:), POINTER :: src, dst
    INTEGER(C_INT) :: status

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_file_image(fapl_id, buf_ptr, buf_len) BIND(C, NAME='H5Pget_file_image')
         IMPORT :: C_INT, C_PTR, HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: fapl_id
         TYPE(C_PTR) :: buf_ptr
         INTEGER(SIZE_T) :: buf_len
       END FUNCTION H5Pget_file_image
    END INTERFACE
    INTERFACE
       INTEGER(C_INT) FUNCTION H5free_memory(mem) BIND(C, NAME='H5free_memory')
         IMPORT :: C_INT, C_PTR
         IMPLICIT NONE
         TYPE(C_PTR), VALUE :: mem
       END FUNCTION H5free_memory
    END INTERFACE

    c_buf = C_NULL_PTR
    c_len = 0
    hdferr = INT(H5Pget_file_image(fapl_id, c_buf, c_len))
    IF(hdferr .LT. 0) RETURN

    buf_len_ptr = c_len

    ! The library returns its own copy of the image; move it to the caller's buffer
    IF(C_ASSOCIATED(c_buf))THEN
       IF(c_len .GT. 0 .AND. C_ASSOCIATED(buf_ptr(1)))THEN
          CALL C_F_POINTER(c_buf, src, (/c_len/))
          CALL C_F_POINTER(buf_ptr(1), dst, (/c_len/))
          dst = src
       ENDIF
       status = H5free_memory(c_buf)
    ENDIF

  END SUBROUTINE h5pget_file_image_f

! *********************************************************************
! Fortran interfaces for H5P functions needed by parallel MPI programs.
! *********************************************************************

#ifdef H5_HAVE_PARALLEL

#ifdef H5_DOXYGEN
!>
!! \ingroup FH5P
!!
!! \brief Stores MPI IO communicator information to the file access property list.
!!
!! \param prp_id File access property list identifier.
!! \param comm   MPI-2 communicator.
!! \param info   MPI-2 info object.
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pset_fapl_mpio()
!!
  SUBROUTINE h5pset_fapl_mpio_f(prp_id, comm, info, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER(KIND=MPI_INTEGER_KIND), INTENT(IN) :: comm
    INTEGER(KIND=MPI_INTEGER_KIND), INTENT(IN) :: info
    INTEGER, INTENT(OUT) :: hdferr
  END SUBROUTINE h5pset_fapl_mpio_f
!>
!! \ingroup FH5P
!!
!! \brief Stores MPI IO communicator information to the file access property list.
!!
!! \note Supports MPI Fortran module mpi_f08
!!
!! \param prp_id File access property list identifier.
!! \param comm   MPI-3 communicator.
!! \param info   MPI-3 info object.
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pset_fapl_mpio()
!!
  SUBROUTINE h5pset_fapl_mpio_f(prp_id, comm, info, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    TYPE(MPI_COMM), INTENT(IN) :: comm
    TYPE(MPI_INFO), INTENT(IN) :: info
    INTEGER, INTENT(OUT) :: hdferr
  END SUBROUTINE h5pset_fapl_mpio_f

#else

  SUBROUTINE h5pset_fapl_mpio_f90(prp_id, comm, info, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER(KIND=MPI_INTEGER_KIND), INTENT(IN) :: comm
    INTEGER(KIND=MPI_INTEGER_KIND), INTENT(IN) :: info
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER FUNCTION h5pset_fapl_mpio_c(prp_id, comm, info) &
            BIND(C,NAME='h5pset_fapl_mpio_c')
         IMPORT :: HID_T, MPI_INTEGER_KIND
         IMPLICIT NONE
         INTEGER(HID_T) :: prp_id
         INTEGER(KIND=MPI_INTEGER_KIND) :: comm
         INTEGER(KIND=MPI_INTEGER_KIND) :: info
       END FUNCTION h5pset_fapl_mpio_c
    END INTERFACE

    hdferr = h5pset_fapl_mpio_c(prp_id, comm, info)

  END SUBROUTINE h5pset_fapl_mpio_f90

#ifdef H5_HAVE_MPI_F08
  SUBROUTINE h5pset_fapl_mpio_f08(prp_id, comm, info, hdferr)
    USE mpi_f08
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    TYPE(MPI_COMM), INTENT(IN) :: comm
    TYPE(MPI_INFO), INTENT(IN) :: info
    INTEGER, INTENT(OUT) :: hdferr

    CALL h5pset_fapl_mpio_f90(prp_id, INT(comm%mpi_val,MPI_INTEGER_KIND), INT(info%mpi_val,MPI_INTEGER_KIND), hdferr)

  END SUBROUTINE h5pset_fapl_mpio_f08
#endif

#endif

#ifdef H5_DOXYGEN
!>
!! \ingroup FH5P
!!
!! \brief Returns MPI communicator information.
!!
!! \param prp_id File access property list identifier.
!! \param comm   MPI-2 communicator.
!! \param info   MPI-2 info object.
!! \param hdferr \fortran_error
!!
!! \attention It is the responsibility of the application to free the MPI objects.
!!
!! See C API: @ref H5Pget_fapl_mpio()
!!
SUBROUTINE h5pget_fapl_mpio_f(prp_id, comm, info, hdferr)
  IMPLICIT NONE
  INTEGER(HID_T), INTENT(IN) :: prp_id
  INTEGER, INTENT(OUT) :: comm
  INTEGER, INTENT(OUT) :: info
  INTEGER, INTENT(OUT) :: hdferr
END SUBROUTINE h5pget_fapl_mpio_f
!>
!! \ingroup FH5P
!!
!! \brief Returns MPI communicator information.
!!
!! \note Supports MPI Fortran module mpi_f08
!!
!! \param prp_id File access property list identifier.
!! \param comm   MPI-3 communicator.
!! \param info   MPI-3 info object.
!! \param hdferr \fortran_error
!!
!! \attention It is the responsibility of the application to free the MPI objects.
!!
!! See C API: @ref H5Pget_fapl_mpio()
!!
SUBROUTINE h5pget_fapl_mpio_f(prp_id, comm, info, hdferr)
  IMPLICIT NONE
  INTEGER(HID_T), INTENT(IN)  :: prp_id
  TYPE(MPI_COMM), INTENT(OUT) :: comm
  TYPE(MPI_INFO), INTENT(OUT) :: info
  INTEGER       , INTENT(OUT) :: hdferr
END SUBROUTINE h5pget_fapl_mpio_f

#else

  SUBROUTINE h5pget_fapl_mpio_f90(prp_id, comm, info, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER(KIND=MPI_INTEGER_KIND), INTENT(OUT) :: comm
    INTEGER(KIND=MPI_INTEGER_KIND), INTENT(OUT) :: info
    INTEGER, INTENT(OUT) :: hdferr

    INTEGER(KIND=C_INT) :: c_comm
    INTEGER(KIND=C_INT) :: c_info

    INTERFACE
       INTEGER FUNCTION h5pget_fapl_mpio_c(prp_id, comm, info) &
            BIND(C,NAME='h5pget_fapl_mpio_c')
         IMPORT :: HID_T, C_INT
         IMPLICIT NONE
         INTEGER(HID_T) :: prp_id
         INTEGER(KIND=C_INT)       :: comm
         INTEGER(KIND=C_INT)       :: info
       END FUNCTION h5pget_fapl_mpio_c
    END INTERFACE

    hdferr = h5pget_fapl_mpio_c(prp_id, c_comm, c_info)

    comm = INT(c_comm,KIND=MPI_INTEGER_KIND)
    info = INT(c_info,KIND=MPI_INTEGER_KIND)

  END SUBROUTINE h5pget_fapl_mpio_f90

#ifdef H5_HAVE_MPI_F08
  SUBROUTINE h5pget_fapl_mpio_f08(prp_id, comm, info, hdferr)
    USE mpi_f08
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    TYPE(MPI_COMM), INTENT(OUT) :: comm
    TYPE(MPI_INFO), INTENT(OUT) :: info
    INTEGER, INTENT(OUT) :: hdferr

    INTEGER(KIND=MPI_INTEGER_KIND) :: tmp_comm
    INTEGER(KIND=MPI_INTEGER_KIND) :: tmp_info

    CALL h5pget_fapl_mpio_f90(prp_id, tmp_comm, tmp_info, hdferr)

    comm%mpi_val = tmp_comm
    info%mpi_val = tmp_info

  END SUBROUTINE h5pget_fapl_mpio_f08
#endif
#endif

#ifdef H5_HAVE_SUBFILING_VFD
!>
!! \ingroup FH5P
!!
!! \brief Modifies the specified File Access Property List to use the #H5FD_SUBFILING driver.
!!
!! \param prp_id     File access property list identifier.
!! \param hdferr     \fortran_error
!! \param vfd_config #H5FD_SUBFILING driver configuration derived type.
!!
!! See C API: @ref H5Pset_fapl_subfiling()
!!
 SUBROUTINE h5pset_fapl_subfiling_f(prp_id, hdferr, vfd_config)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, INTENT(OUT) :: hdferr
    TYPE(H5FD_subfiling_config_t), OPTIONAL, TARGET :: vfd_config
    TYPE(C_PTR) :: f_ptr

    INTERFACE
       INTEGER FUNCTION H5Pset_fapl_subfiling(prp_id, vfd_config) &
            BIND(C,NAME='H5Pset_fapl_subfiling')
         IMPORT :: HID_T, C_PTR
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         TYPE(C_PTR)   , VALUE :: vfd_config
       END FUNCTION h5pset_fapl_subfiling
    END INTERFACE

    IF(PRESENT(vfd_config))THEN
       f_ptr = C_LOC(vfd_config)
    ELSE
       f_ptr = C_NULL_PTR
    ENDIF

    hdferr = h5pset_fapl_subfiling(prp_id, f_ptr)

  END SUBROUTINE h5pset_fapl_subfiling_f

!>
!! \ingroup FH5P
!!
!! \brief Queries a File Access Property List for #H5FD_SUBFILING file driver properties.
!!
!! \param prp_id     File access property list identifier.
!! \param vfd_config #H5FD_SUBFILING driver configuration derived type.
!! \param hdferr     \fortran_error
!!
!! See C API: @ref H5Pget_fapl_subfiling()
!!
  SUBROUTINE h5pget_fapl_subfiling_f(prp_id, vfd_config, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    TYPE(H5FD_subfiling_config_t), TARGET :: vfd_config
    INTEGER, INTENT(OUT) :: hdferr
    TYPE(C_PTR) :: f_ptr

    INTERFACE
       INTEGER FUNCTION H5Pget_fapl_subfiling(prp_id, vfd_config) &
            BIND(C,NAME='H5Pget_fapl_subfiling')
         IMPORT :: HID_T, C_PTR
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         TYPE(C_PTR)   , VALUE :: vfd_config
       END FUNCTION H5Pget_fapl_subfiling
    END INTERFACE

    f_ptr = C_LOC(vfd_config)
    hdferr = h5pget_fapl_subfiling(prp_id, f_ptr)

  END SUBROUTINE h5pget_fapl_subfiling_f

!>
!! \ingroup FH5P
!!
!! \brief Modifies the specified File Access Property List to use the #H5FD_IOC driver.
!!
!! \param prp_id     File access property list identifier.
!! \param hdferr     \fortran_error
!! \param vfd_config #H5FD_IOC driver configuration derived type.
!!
!! See C API: @ref H5Pset_fapl_ioc()
!!
 SUBROUTINE h5pset_fapl_ioc_f(prp_id, hdferr, vfd_config)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    TYPE(H5FD_ioc_config_t), OPTIONAL, TARGET :: vfd_config
    INTEGER, INTENT(OUT) :: hdferr
    TYPE(C_PTR) :: f_ptr

    INTERFACE
       INTEGER FUNCTION H5Pset_fapl_ioc(prp_id, vfd_config) &
            BIND(C,NAME='H5Pset_fapl_ioc')
         IMPORT :: HID_T, C_PTR
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         TYPE(C_PTR)   , VALUE :: vfd_config
       END FUNCTION h5pset_fapl_ioc
    END INTERFACE

    IF(PRESENT(vfd_config))THEN
       f_ptr = C_LOC(vfd_config)
    ELSE
       f_ptr = C_NULL_PTR
    ENDIF

    hdferr = h5pset_fapl_ioc(prp_id, f_ptr)

  END SUBROUTINE h5pset_fapl_ioc_f

!>
!! \ingroup FH5P
!!
!! \brief Queries a File Access Property List for #H5FD_IOC file driver properties.
!!
!! \param prp_id     File access property list identifier.
!! \param vfd_config #H5FD_IOC driver configuration derived type.
!! \param hdferr     \fortran_error
!!
!! See C API: @ref H5Pget_fapl_ioc()
!!
  SUBROUTINE h5pget_fapl_ioc_f(prp_id, vfd_config, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    TYPE(H5FD_ioc_config_t), TARGET :: vfd_config
    INTEGER, INTENT(OUT) :: hdferr
    TYPE(C_PTR) :: f_ptr

    INTERFACE
       INTEGER FUNCTION H5Pget_fapl_ioc(prp_id, vfd_config) &
            BIND(C,NAME='H5Pget_fapl_ioc')
         IMPORT :: HID_T, C_PTR
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         TYPE(C_PTR)   , VALUE :: vfd_config
       END FUNCTION H5Pget_fapl_ioc
    END INTERFACE

    f_ptr = C_LOC(vfd_config)
    hdferr = h5pget_fapl_ioc(prp_id, f_ptr)

  END SUBROUTINE h5pget_fapl_ioc_f

#endif

!>
!! \ingroup FH5P
!!
!! \brief Retrieves local and global causes that broke collective I/O on the last parallel I/O call.
!!
!! \param plist_id                   Dataset transfer property list identifier
!! \param local_no_collective_cause  An enumerated set value indicating the causes that prevented collective I/O in the local process
!! \param global_no_collective_cause An enumerated set value indicating the causes across all processes that prevented collective I/O
!! \param hdferr                     \fortran_error
!!
!! See C API: @ref H5Pget_mpio_no_collective_cause()
!!
   SUBROUTINE h5pget_mpio_no_collective_cause_f(plist_id, local_no_collective_cause, global_no_collective_cause, hdferr)
     IMPLICIT NONE
     INTEGER(HID_T)    , INTENT(IN)  :: plist_id
     INTEGER, INTENT(OUT) :: local_no_collective_cause
     INTEGER, INTENT(OUT) :: global_no_collective_cause
     INTEGER           , INTENT(OUT) :: hdferr

     INTEGER(C_INT32_T) :: c_local_no_collective_cause
     INTEGER(C_INT32_T) :: c_global_no_collective_cause

     INTERFACE
        INTEGER(C_INT) FUNCTION H5Pget_mpio_no_collective_cause(plist_id, local_no_collective_cause, global_no_collective_cause) &
             BIND(C, NAME='H5Pget_mpio_no_collective_cause')
          IMPORT :: HID_T, C_INT, C_INT32_T
          IMPLICIT NONE
          INTEGER(HID_T)    , VALUE :: plist_id
          INTEGER(C_INT32_T) :: local_no_collective_cause
          INTEGER(C_INT32_T) :: global_no_collective_cause
        END FUNCTION H5Pget_mpio_no_collective_cause
     END INTERFACE

     hdferr = INT(H5Pget_mpio_no_collective_cause(plist_id, c_local_no_collective_cause, c_global_no_collective_cause))

     local_no_collective_cause = INT(c_local_no_collective_cause)
     global_no_collective_cause = INT(c_global_no_collective_cause)

   END SUBROUTINE h5pget_mpio_no_collective_cause_f

#ifdef H5_DOXYGEN
!>
!! \ingroup FH5P
!!
!! \brief Set the MPI communicator and information.
!!
!! \param prp_id File access property list identifier.
!! \param comm   MPI-2 communicator.
!! \param info   MPI-2 info object.
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pset_mpi_params()
!!
  SUBROUTINE H5Pset_mpi_params_f(prp_id, comm, info, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN)  :: prp_id
    INTEGER(KIND=MPI_INTEGER_KIND), INTENT(IN)  :: comm
    INTEGER(KIND=MPI_INTEGER_KIND), INTENT(IN)  :: info
    INTEGER       , INTENT(OUT) :: hdferr
  END SUBROUTINE H5Pset_mpi_params_f
!>
!! \ingroup FH5P
!!
!! \brief Set the MPI communicator and information.
!!
!! \note Supports MPI Fortran module mpi_f08
!!
!! \param prp_id File access property list identifier.
!! \param comm   MPI-3 communicator.
!! \param info   MPI-3 info object.
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pset_mpi_params()
!!
  SUBROUTINE H5Pset_mpi_params_f(prp_id, comm, info, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN)  :: prp_id
    TYPE(MPI_COMM), INTENT(IN)  :: comm
    TYPE(MPI_INFO), INTENT(IN)  :: info
    INTEGER       , INTENT(OUT) :: hdferr
  END SUBROUTINE H5Pset_mpi_params_f

#else

  SUBROUTINE H5Pset_mpi_params_f90(prp_id, comm, info, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN)  :: prp_id
    INTEGER(KIND=MPI_INTEGER_KIND), INTENT(IN)  :: comm
    INTEGER(KIND=MPI_INTEGER_KIND), INTENT(IN)  :: info
    INTEGER       , INTENT(OUT) :: hdferr

    INTERFACE
       INTEGER FUNCTION h5pset_mpi_params_c(prp_id, comm, info) &
            BIND(C,NAME='h5pset_mpi_params_c')
         IMPORT :: HID_T, MPI_INTEGER_KIND
         IMPLICIT NONE
         INTEGER(HID_T) :: prp_id
         INTEGER(KIND=MPI_INTEGER_KIND) :: comm
         INTEGER(KIND=MPI_INTEGER_KIND) :: info
       END FUNCTION H5pset_mpi_params_c
    END INTERFACE

    hdferr = H5Pset_mpi_params_c(prp_id, comm, info)

  END SUBROUTINE H5Pset_mpi_params_f90

#ifdef H5_HAVE_MPI_F08
  SUBROUTINE H5Pset_mpi_params_f08(prp_id, comm, info, hdferr)
    USE mpi_f08
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN)  :: prp_id
    TYPE(MPI_COMM), INTENT(IN)  :: comm
    TYPE(MPI_INFO), INTENT(IN)  :: info
    INTEGER       , INTENT(OUT) :: hdferr

    CALL H5Pset_mpi_params_f90(prp_id, comm%mpi_val, info%mpi_val, hdferr)

  END SUBROUTINE H5Pset_mpi_params_f08
#endif

#endif

#ifdef H5_DOXYGEN
!>
!! \ingroup FH5P
!!
!! \brief Get the MPI communicator and info.
!!
!! \param prp_id File access property list identifier.
!! \param comm   MPI-2 communicator.
!! \param info   MPI-2 info object.
!! \param hdferr \fortran_error
!!
!! See C API: @ref H5Pget_mpi_params()
!!
  SUBROUTINE H5Pget_mpi_params_f(prp_id, comm, info, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN)  :: prp_id
    INTEGER, INTENT(OUT) :: comm
    INTEGER, INTENT(OUT) :: info
    INTEGER       , INTENT(OUT) :: hdferr
  END SUBROUTINE H5Pget_mpi_params_f
!>
!! \ingroup FH5P
!!
!! \brief Get the MPI communicator and information.
!!
!! \note Supports MPI Fortran module mpi_f08
!!
!! \param prp_id File access property list identifier.
!! \param comm   MPI-3 communicator.
!! \param info   MPI-3 info object.
!! \param hdferr \fortran_error
!!
!! \attention It is the responsibility of the application to free the MPI objects.
!!
!! See C API: @ref H5Pget_mpi_params()
!!
  SUBROUTINE H5Pget_mpi_params_f(prp_id, comm, info, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN)  :: prp_id
    TYPE(MPI_COMM), INTENT(OUT) :: comm
    TYPE(MPI_INFO), INTENT(OUT) :: info
    INTEGER       , INTENT(OUT) :: hdferr
  END SUBROUTINE H5Pget_mpi_params_f

#else

  SUBROUTINE H5Pget_mpi_params_f90(prp_id, comm, info, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN)  :: prp_id
    INTEGER(KIND=MPI_INTEGER_KIND), INTENT(OUT) :: comm
    INTEGER(KIND=MPI_INTEGER_KIND), INTENT(OUT) :: info
    INTEGER       , INTENT(OUT) :: hdferr

    INTEGER(KIND=C_INT) :: c_comm
    INTEGER(KIND=C_INT) :: c_info

    INTERFACE
       INTEGER FUNCTION h5pget_mpi_params_c(prp_id, comm, info) &
            BIND(C,NAME='h5pget_mpi_params_c')
         IMPORT :: HID_T, C_INT
         IMPLICIT NONE
         INTEGER(HID_T) :: prp_id
         INTEGER(KIND=C_INT) :: comm
         INTEGER(KIND=C_INT) :: info
       END FUNCTION H5pget_mpi_params_c
    END INTERFACE

    hdferr = H5Pget_mpi_params_c(prp_id, c_comm, c_info)

    comm = INT(c_comm,KIND=MPI_INTEGER_KIND)
    info = INT(c_info,KIND=MPI_INTEGER_KIND)

  END SUBROUTINE H5Pget_mpi_params_f90

#ifdef H5_HAVE_MPI_F08
  SUBROUTINE H5Pget_mpi_params_f08(prp_id, comm, info, hdferr)
    USE mpi_f08
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN)  :: prp_id
    TYPE(MPI_COMM), INTENT(OUT) :: comm
    TYPE(MPI_INFO), INTENT(OUT) :: info
    INTEGER       , INTENT(OUT) :: hdferr

    INTEGER(KIND=MPI_INTEGER_KIND) :: tmp_comm
    INTEGER(KIND=MPI_INTEGER_KIND) :: tmp_info

    CALL H5Pget_mpi_params_f90(prp_id, tmp_comm, tmp_info, hdferr)

    comm%mpi_val = tmp_comm
    info%mpi_val = tmp_info

  END SUBROUTINE H5Pget_mpi_params_f08
#endif

#endif

!>
!! \ingroup FH5P
!!
!! \brief Sets data transfer mode.
!!
!! \param prp_id         Data transfer property list identifier.
!! \param data_xfer_mode Transfer mode; possible values are:
!!                       \li H5FD_MPIO_INDEPENDENT_F
!!                       \li H5FD_MPIO_COLLECTIVE_F
!! \param hdferr         \fortran_error
!!
!! See C API: @ref H5Pset_dxpl_mpio()
!!
  SUBROUTINE h5pset_dxpl_mpio_f(prp_id, data_xfer_mode, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, INTENT(IN) :: data_xfer_mode
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_dxpl_mpio(prp_id, data_xfer_mode) BIND(C, NAME='H5Pset_dxpl_mpio')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         INTEGER(C_INT), VALUE :: data_xfer_mode
       END FUNCTION H5Pset_dxpl_mpio
    END INTERFACE

    hdferr = INT(H5Pset_dxpl_mpio(prp_id, INT(data_xfer_mode, C_INT)))

  END SUBROUTINE h5pset_dxpl_mpio_f

!>
!! \ingroup FH5P
!!
!! \brief Returns the data transfer mode.
!!
!! \param prp_id         Data transfer property list identifier.
!! \param data_xfer_mode Transfer mode; possible values are:
!!                       \li H5FD_MPIO_INDEPENDENT_F
!!                       \li H5FD_MPIO_COLLECTIVE_F
!! \param hdferr         \fortran_error
!!
!! See C API: @ref H5Pget_dxpl_mpio()
!!
  SUBROUTINE h5pget_dxpl_mpio_f(prp_id, data_xfer_mode, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER, INTENT(OUT) :: data_xfer_mode
    INTEGER, INTENT(OUT) :: hdferr
    INTEGER(C_INT) :: c_data_xfer_mode

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_dxpl_mpio(prp_id, data_xfer_mode) BIND(C, NAME='H5Pget_dxpl_mpio')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         INTEGER(C_INT) :: data_xfer_mode
       END FUNCTION H5Pget_dxpl_mpio
    END INTERFACE

    hdferr = INT(H5Pget_dxpl_mpio(prp_id, c_data_xfer_mode))
    IF(hdferr .LT. 0) RETURN

    data_xfer_mode = INT(c_data_xfer_mode)

  END SUBROUTINE h5pget_dxpl_mpio_f

!>
!! \ingroup FH5P
!!
!! \brief Retrieves the type of I/O that HDF5 actually performed on the last
!!       parallel I/O call. This is not necessarily the type of I/O requested.
!!
!! \param dxpl_id        Dataset transfer property list identifier.
!! \param actual_io_mode The type of I/O performed by this process.
!! \param hdferr         \fortran_error
!!
!! See C API: @ref H5Pget_mpio_actual_io_mode()
!!
  SUBROUTINE h5pget_mpio_actual_io_mode_f(dxpl_id, actual_io_mode, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN)  :: dxpl_id
    INTEGER       , INTENT(OUT) :: actual_io_mode
    INTEGER       , INTENT(OUT) :: hdferr
    INTEGER(C_INT) :: c_actual_io_mode

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_mpio_actual_io_mode(dxpl_id, actual_io_mode) &
            BIND(C, NAME='H5Pget_mpio_actual_io_mode')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: dxpl_id
         INTEGER(C_INT) :: actual_io_mode
       END FUNCTION H5Pget_mpio_actual_io_mode
    END INTERFACE

    hdferr = INT(H5Pget_mpio_actual_io_mode(dxpl_id, c_actual_io_mode))
    IF(hdferr .LT. 0) RETURN

    actual_io_mode = INT(c_actual_io_mode)

  END SUBROUTINE h5pget_mpio_actual_io_mode_f

!>
!! \ingroup FH5P
!!
!! \brief Sets requirement whether HDF5 metadata read operations using the access property
!!        list are required to be collective or independent. If collective requirement is
!!        selected, the HDF5 library will optimize the metadata reads improving performance.
!!        The default setting is independent (false).
!!
!! \param plist_id      File access property list identifier.
!! \param is_collective Indicates if metadata writes are collective or not.
!! \param hdferr        \fortran_error
!!
!! See C API: @ref H5Pset_all_coll_metadata_ops()
!!
  SUBROUTINE h5pset_all_coll_metadata_ops_f(plist_id, is_collective, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T)  , INTENT(IN)  :: plist_id
    LOGICAL, INTENT(IN)           :: is_collective
    INTEGER, INTENT(OUT)          :: hdferr
    LOGICAL(C_BOOL) :: c_is_collective

    INTERFACE
       INTEGER FUNCTION h5pset_all_coll_metadata_ops(plist_id, is_collective) BIND(C, NAME='H5Pset_all_coll_metadata_ops')
         IMPORT :: HID_T, C_BOOL
         IMPLICIT NONE
         INTEGER(HID_T) , INTENT(IN), VALUE :: plist_id
         LOGICAL(C_BOOL), INTENT(IN), VALUE :: is_collective
       END FUNCTION h5pset_all_coll_metadata_ops
    END INTERFACE

    ! Transfer value of Fortran LOGICAL to C c_bool type
    c_is_collective = HD5c_bool(is_collective)

    hdferr = INT(H5Pset_all_coll_metadata_ops(plist_id, c_is_collective))

  END SUBROUTINE h5pset_all_coll_metadata_ops_f

!>
!! \ingroup FH5P
!!
!! \brief Retrieves metadata read mode from the access property list.
!!
!! \param plist_id      File access property list identifier.
!! \param is_collective Collective access setting.
!! \param hdferr        \fortran_error
!!
!! See C API: @ref H5Pget_all_coll_metadata_ops()
!!
  SUBROUTINE h5pget_all_coll_metadata_ops_f(plist_id, is_collective, hdferr)

    IMPLICIT NONE
    INTEGER(HID_T)  , INTENT(IN)  :: plist_id
    LOGICAL, INTENT(OUT)          :: is_collective
    INTEGER, INTENT(OUT)          :: hdferr
    LOGICAL(C_BOOL) :: c_is_collective

    INTERFACE
       INTEGER FUNCTION h5pget_all_coll_metadata_ops(plist_id, is_collective) BIND(C, NAME='H5Pget_all_coll_metadata_ops')
         IMPORT :: HID_T, C_BOOL
         IMPLICIT NONE
         INTEGER(HID_T) , INTENT(IN), VALUE :: plist_id
         LOGICAL(C_BOOL), INTENT(OUT) :: is_collective
       END FUNCTION h5pget_all_coll_metadata_ops
    END INTERFACE

    hdferr = INT(H5Pget_all_coll_metadata_ops(plist_id, c_is_collective))

    ! Transfer value of C c_bool type to Fortran LOGICAL
    is_collective = c_is_collective

  END SUBROUTINE h5pget_all_coll_metadata_ops_f

!>
!! \ingroup FH5P
!!
!! \brief Sets metadata writes to collective or independent. Default setting is independent (false).
!!
!! \param plist_id      File access property list identifier.
!! \param is_collective Indicates if metadata writes are collective or not.
!! \param hdferr        \fortran_error
!!
!! See C API: @ref H5Pset_coll_metadata_write()
!!
  SUBROUTINE h5pset_coll_metadata_write_f(plist_id, is_collective, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T)  , INTENT(IN)  :: plist_id
    LOGICAL, INTENT(IN)           :: is_collective
    INTEGER, INTENT(OUT)          :: hdferr
    LOGICAL(C_BOOL) :: c_is_collective

    INTERFACE
       INTEGER FUNCTION h5pset_coll_metadata_write(plist_id, is_collective) BIND(C, NAME='H5Pset_coll_metadata_write')
         IMPORT :: HID_T, C_BOOL
         IMPLICIT NONE
         INTEGER(HID_T) , INTENT(IN), VALUE :: plist_id
         LOGICAL(C_BOOL), INTENT(IN), VALUE :: is_collective
       END FUNCTION h5pset_coll_metadata_write
    END INTERFACE

    ! Transfer value of Fortran LOGICAL to C c_bool type
    c_is_collective = HD5c_bool(is_collective)

    hdferr = INT(H5Pset_coll_metadata_write(plist_id, c_is_collective))

  END SUBROUTINE h5pset_coll_metadata_write_f

!>
!! \ingroup FH5P
!!
!! \brief Retrieves metadata write mode from the file access property list.
!!
!! \param plist_id      File access property list identifier.
!! \param is_collective Collective access setting.
!! \param hdferr        \fortran_error
!!
!! See C API: @ref H5Pget_coll_metadata_write()
!!
  SUBROUTINE h5pget_coll_metadata_write_f(plist_id, is_collective, hdferr)

    IMPLICIT NONE
    INTEGER(HID_T)  , INTENT(IN)  :: plist_id
    LOGICAL, INTENT(OUT)          :: is_collective
    INTEGER, INTENT(OUT)          :: hdferr
    LOGICAL(C_BOOL) :: c_is_collective

    INTERFACE
       INTEGER FUNCTION h5pget_coll_metadata_write(plist_id, is_collective) BIND(C, NAME='H5Pget_coll_metadata_write')
         IMPORT :: HID_T, C_BOOL
         IMPLICIT NONE
         INTEGER(HID_T) , INTENT(IN), VALUE :: plist_id
         LOGICAL(C_BOOL), INTENT(OUT) :: is_collective
       END FUNCTION h5pget_coll_metadata_write
    END INTERFACE

    hdferr = INT(H5Pget_coll_metadata_write(plist_id, c_is_collective))

    ! Transfer value of C c_bool type to Fortran LOGICAL
    is_collective = c_is_collective

  END SUBROUTINE h5pget_coll_metadata_write_f

#endif

!
! V I R T U A L  D A T S E T S
!

!>
!! \ingroup FH5P
!!
!! \brief Sets the view of the virtual dataset (VDS) to include or exclude missing mapped elements.
!!
!! \param dapl_id Identifier Of the virtual dataset access property list.
!! \param view    Flag specifying the extent of the data to be included in the view. Valid values are:
!!                \li H5D_VDS_FIRST_MISSING_F
!!                \li H5D_VDS_LAST_AVAILABLE_F
!! \param hdferr  \fortran_error
!!
!! See C API: @ref H5Pset_virtual_view()
!!
  SUBROUTINE h5pset_virtual_view_f(dapl_id, view, hdferr)
    IMPLICIT NONE

    INTEGER(HID_T), INTENT(IN)  :: dapl_id
    INTEGER       , INTENT(IN)  :: view
    INTEGER       , INTENT(OUT) :: hdferr

    INTERFACE
       INTEGER FUNCTION h5pset_virtual_view(dapl_id, view) BIND(C,NAME='H5Pset_virtual_view')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), INTENT(IN), VALUE :: dapl_id
         INTEGER(C_INT), INTENT(IN), VALUE :: view
       END FUNCTION h5pset_virtual_view
    END INTERFACE

    hdferr = INT( h5pset_virtual_view(dapl_id, INT(view,C_INT)) )

  END SUBROUTINE h5pset_virtual_view_f

!>
!! \ingroup FH5P
!!
!! \brief Retrieves the view of a virtual dataset accessed with dapl_id.
!!
!! \param dapl_id Dataset access property list identifier for the virtual dataset.
!! \param view    The flag specifying the view of the virtual dataset. Valid values are:
!!                \li H5D_VDS_FIRST_MISSING_F
!!                \li H5D_VDS_LAST_AVAILABLE_F
!! \param hdferr  \fortran_error
!!
!! See C API: @ref H5Pget_virtual_view()
!!
  SUBROUTINE h5pget_virtual_view_f(dapl_id, view, hdferr)
    IMPLICIT NONE

    INTEGER(HID_T), INTENT(IN)  :: dapl_id
    INTEGER       , INTENT(INOUT) :: view
    INTEGER       , INTENT(OUT) :: hdferr
    INTEGER(C_INT) :: view_enum
    INTERFACE
       INTEGER FUNCTION h5pget_virtual_view(dapl_id, view) BIND(C,NAME='H5Pget_virtual_view')
         IMPORT :: C_INT, HID_T
         IMPLICIT NONE
         INTEGER(HID_T), INTENT(IN), VALUE :: dapl_id
         INTEGER(C_INT), INTENT(OUT) :: view
       END FUNCTION h5pget_virtual_view
    END INTERFACE

    hdferr = INT( h5pget_virtual_view(dapl_id, view_enum) )
    view = INT(view_enum)

  END SUBROUTINE h5pget_virtual_view_f

!>
!! \ingroup FH5P
!!
!! \brief Sets the maximum number of missing source files and/or datasets with the printf-style names
!!        when getting the extent of an unlimited virtual dataset.
!!
!! \param dapl_id  Dataset access property list identifier for the virtual dataset.
!! \param gap_size Maximum number of files and/or datasets allowed to be missing for determining
!!                 the extent of an unlimited virtual dataset with printf-style mappings.
!! \param hdferr   \fortran_error
!!
!! See C API: @ref H5Pset_virtual_printf_gap()
!!
  SUBROUTINE h5pset_virtual_printf_gap_f(dapl_id, gap_size, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T)  , INTENT(IN)  :: dapl_id
    INTEGER(HSIZE_T), INTENT(IN)  :: gap_size
    INTEGER         , INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER FUNCTION h5pset_virtual_printf_gap(dapl_id, gap_size) BIND(C,NAME='H5Pset_virtual_printf_gap')
         IMPORT :: HID_T, HSIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), INTENT(IN), VALUE :: dapl_id
         INTEGER(HSIZE_T), INTENT(IN), VALUE :: gap_size
       END FUNCTION h5pset_virtual_printf_gap
    END INTERFACE

    hdferr = INT( h5pset_virtual_printf_gap(dapl_id, gap_size) )

  END SUBROUTINE h5pset_virtual_printf_gap_f

!>
!! \ingroup FH5P
!!
!! \brief Returns the maximum number of missing source files and/or datasets with the
!!        printf-style names when getting the extent for an unlimited virtual dataset.
!!
!! \param dapl_id  Dataset access property list identifier for the virtual dataset.
!! \param gap_size Maximum Number of the files and/or datasets allowed to be missing for
!!                 determining the extent of an unlimited virtual dataset with printf-style mappings.
!! \param hdferr   \fortran_error
!!
!! See C API: @ref H5Pget_virtual_printf_gap()
!!
  SUBROUTINE h5pget_virtual_printf_gap_f(dapl_id, gap_size, hdferr)
    IMPLICIT NONE

    INTEGER(HID_T)  , INTENT(IN)  :: dapl_id
    INTEGER(HSIZE_T), INTENT(OUT) :: gap_size
    INTEGER         , INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER FUNCTION h5pget_virtual_printf_gap(dapl_id, gap_size) BIND(C,NAME='H5Pget_virtual_printf_gap')
         IMPORT :: HID_T, HSIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), INTENT(IN), VALUE :: dapl_id
         INTEGER(HSIZE_T), INTENT(OUT) :: gap_size
       END FUNCTION h5pget_virtual_printf_gap
    END INTERFACE

    hdferr = INT( h5pget_virtual_printf_gap(dapl_id, gap_size) )

  END SUBROUTINE h5pget_virtual_printf_gap_f

!>
!! \ingroup FH5P
!!
!! \brief Sets the mapping between virtual and source datasets.
!!
!! \param dcpl_id       The identifier of the dataset creation property list that will be used when creating the
!!                      virtual dataset.
!! \param vspace_id     The dataspace identifier with the selection within the virtual dataset applied, possibly an
!!                      unlimited selection.
!! \param src_file_name The name of the HDF5 file where the source dataset is located.
!! \param src_dset_name The path to the HDF5 dataset in the file specified by src_file_name.
!! \param src_space_id  The source dataset&apos;s dataspace identifier with a selection applied, possibly an unlimited selection.
!! \param hdferr        \fortran_error
!!
!! See C API: @ref H5Pset_virtual()
!!
  SUBROUTINE h5pset_virtual_f(dcpl_id, vspace_id, src_file_name, src_dset_name, src_space_id, hdferr)
    IMPLICIT NONE

    INTEGER(HID_T), INTENT(IN)   :: dcpl_id
    INTEGER(HID_T), INTENT(IN)   :: vspace_id
    CHARACTER(LEN=*), INTENT(IN) :: src_file_name
    CHARACTER(LEN=*), INTENT(IN) :: src_dset_name
    INTEGER(HID_T), INTENT(IN)   :: src_space_id
    INTEGER, INTENT(OUT)         :: hdferr
    CHARACTER(LEN=LEN_TRIM(src_file_name)+1,KIND=C_CHAR) :: c_src_file_name
    CHARACTER(LEN=LEN_TRIM(src_dset_name)+1,KIND=C_CHAR) :: c_src_dset_name

    INTERFACE
       INTEGER FUNCTION h5pset_virtual(dcpl_id, vspace_id, c_src_file_name, c_src_dset_name, src_space_id) &
            BIND(C,NAME='H5Pset_virtual')
         IMPORT :: C_CHAR
         IMPORT :: HID_T
         IMPLICIT NONE
         INTEGER(HID_T), INTENT(IN), VALUE :: dcpl_id
         INTEGER(HID_T), INTENT(IN), VALUE :: vspace_id
         CHARACTER(KIND=C_CHAR), DIMENSION(*), INTENT(IN) :: c_src_file_name
         CHARACTER(KIND=C_CHAR), DIMENSION(*), INTENT(IN) :: c_src_dset_name
         INTEGER(HID_T), INTENT(IN), VALUE :: src_space_id
       END FUNCTION h5pset_virtual
    END INTERFACE

    c_src_file_name = TRIM(src_file_name)//C_NULL_CHAR
    c_src_dset_name = TRIM(src_dset_name)//C_NULL_CHAR

    hdferr = h5pset_virtual(dcpl_id, vspace_id, c_src_file_name, c_src_dset_name, src_space_id)

  END SUBROUTINE h5pset_virtual_f

!>
!! \ingroup FH5P
!!
!! \brief Gets the number of mappings for the virtual dataset.
!!
!! \param dcpl_id The identifier of the virtual dataset creation property list.
!! \param count   The number of mappings.
!! \param hdferr  \fortran_error
!!
!! See C API: @ref H5Pget_virtual_count()
!!
  SUBROUTINE h5pget_virtual_count_f(dcpl_id, count, hdferr)

    IMPLICIT NONE

    INTEGER(HID_T), INTENT(IN)   :: dcpl_id
    INTEGER(SIZE_T), INTENT(OUT) :: count
    INTEGER, INTENT(OUT)         :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION h5pget_virtual_count(dcpl_id, count) BIND(C,NAME='H5Pget_virtual_count')
         IMPORT :: HID_T, SIZE_T, C_INT
         IMPLICIT NONE
         INTEGER(HID_T) , INTENT(IN), VALUE :: dcpl_id
         INTEGER(SIZE_T), INTENT(OUT) :: count
       END FUNCTION h5pget_virtual_count
    END INTERFACE

    hdferr = INT( h5pget_virtual_count(dcpl_id, count))

  END SUBROUTINE h5pget_virtual_count_f

!>
!! \ingroup FH5P
!!
!! \brief Gets a dataspace identifier for the selection within the virtual dataset used in the mapping.
!!
!! \param dcpl_id The identifier of the virtual dataset creation property list.
!! \param index   Mapping index. The value of index is 0 (zero) or greater and less than count (0 ≤ index < count),
!!                where count is the number of mappings returned by h5pget_virtual_count.
!! \param ds_id   Valid dataspace identifier identifier if successful; otherwise returns H5I_INVALID_HID_F.
!! \param hdferr  \fortran_error
!!
!! See C API: @ref H5Pget_virtual_vspace()
!!
  SUBROUTINE h5pget_virtual_vspace_f(dcpl_id, index, ds_id, hdferr)
    IMPLICIT NONE

    INTEGER(HID_T) , INTENT(IN)  :: dcpl_id
    INTEGER(SIZE_T), INTENT(IN)  :: index
    INTEGER(HID_T) , INTENT(OUT) :: ds_id
    INTEGER, INTENT(OUT)         :: hdferr

    INTERFACE
       INTEGER(HID_T) FUNCTION h5pget_virtual_vspace(dcpl_id, index) BIND(C,NAME='H5Pget_virtual_vspace')
         IMPORT :: HID_T, SIZE_T
         IMPLICIT NONE
         INTEGER(HID_T) , INTENT(IN), VALUE :: dcpl_id
         INTEGER(SIZE_T), INTENT(IN), VALUE :: index
       END FUNCTION h5pget_virtual_vspace
    END INTERFACE

    ds_id = h5pget_virtual_vspace(dcpl_id, index)

    hdferr = 0
    IF(ds_id.LT.0) hdferr = -1

END SUBROUTINE h5pget_virtual_vspace_f

!>
!! \ingroup FH5P
!!
!! \brief Gets a dataspace identifier for the selection within the source dataset used in the mapping.
!!
!! \param dcpl_id The Identifier of the virtual dataset creation property list.
!! \param index   Mapping index.The value of index is 0 (zero) or greater and less than count (0 ≤ index < count),
!!                where count is the number of mappings returned by h5pget_virtual_count.
!! \param ds_id   Dataspace identifier.
!! \param hdferr  \fortran_error
!!
!! See C API: @ref H5Pget_virtual_srcspace()
!!
SUBROUTINE h5pget_virtual_srcspace_f(dcpl_id, index, ds_id, hdferr)
  IMPLICIT NONE

  INTEGER(HID_T) , INTENT(IN)  :: dcpl_id
  INTEGER(SIZE_T), INTENT(IN)  :: index
  INTEGER(HID_T) , INTENT(OUT) :: ds_id
  INTEGER, INTENT(OUT)         :: hdferr

  INTERFACE
     INTEGER(HID_T) FUNCTION h5pget_virtual_srcspace(dcpl_id, index) BIND(C,NAME='H5Pget_virtual_srcspace')
       IMPORT :: HID_T, SIZE_T
         IMPLICIT NONE
       INTEGER(HID_T) , INTENT(IN), VALUE :: dcpl_id
       INTEGER(SIZE_T), INTENT(IN), VALUE :: index
     END FUNCTION h5pget_virtual_srcspace
  END INTERFACE

  ds_id = h5pget_virtual_srcspace(dcpl_id, index)

  hdferr = 0
  IF(ds_id.LT.0) hdferr = -1

END SUBROUTINE h5pget_virtual_srcspace_f

!>
!! \ingroup FH5P
!!
!! \brief Gets the filename of a source dataset used in the mapping.
!!
!! \param dcpl_id  The identifier of the virtual dataset creation property list.
!! \param index    Mapping index. The value of index is 0 (zero) or greater and less than count (0 ≤ index < count),
!!                 where count is the number of mappings returned by h5pget_virtual_count.
!! \param name     A buffer containing the name of the file containing the source dataset.
!! \param hdferr   \fortran_error
!! \param name_len The size of name needed to hold the filename. (OUT)
!!
!!
!! See C API: @ref H5Pget_virtual_filename()
!!
SUBROUTINE h5pget_virtual_filename_f(dcpl_id, index, name, hdferr, name_len)

  IMPLICIT NONE
  INTEGER(HID_T)  , INTENT(IN)  :: dcpl_id
  INTEGER(SIZE_T) , INTENT(IN)  :: index
  CHARACTER(LEN=*), INTENT(OUT) :: name
  INTEGER, INTENT(OUT)          :: hdferr
  INTEGER(SIZE_T), OPTIONAL     :: name_len

  CHARACTER(LEN=1,KIND=C_CHAR), DIMENSION(1:LEN(name)+1), TARGET :: c_name
  TYPE(C_PTR) :: f_ptr

  INTERFACE
     INTEGER(SIZE_T) FUNCTION h5pget_virtual_filename(dcpl_id, index, name, size) BIND(C, NAME='H5Pget_virtual_filename')
       IMPORT :: HID_T, SIZE_T, C_PTR
         IMPLICIT NONE
       INTEGER(HID_T) , INTENT(IN), VALUE :: dcpl_id
       INTEGER(SIZE_T), INTENT(IN), VALUE :: index
       TYPE(C_PTR), VALUE :: name
       INTEGER(SIZE_T), INTENT(IN), VALUE :: size
     END FUNCTION h5pget_virtual_filename
  END INTERFACE

  hdferr = 0
  IF(PRESENT(name_len))THEN
     name_len = INT(h5pget_virtual_filename(dcpl_id, index, C_NULL_PTR, 0_SIZE_T), SIZE_T)
     IF(name_len.LT.0) hdferr = -1
  ELSE
     f_ptr = C_LOC(c_name(1)(1:1))

     IF(INT(h5pget_virtual_filename(dcpl_id, index, f_ptr, INT(LEN(name)+1,SIZE_T)), SIZE_T).LT.0)THEN
        hdferr = -1
     ELSE
        CALL HD5c2fstring(name, c_name, LEN(name,KIND=SIZE_T), LEN(name,KIND=SIZE_T)+1_SIZE_T )
     ENDIF

  ENDIF

END SUBROUTINE h5pget_virtual_filename_f

!>
!! \ingroup FH5P
!!
!! \brief Gets the name of a source dataset used in the mapping.
!!
!! \param dcpl_id  The identifier of the virtual dataset creation property list.
!! \param index    Mapping index. The value of index is 0 (zero) or greater and less than count (0 ≤ index < count),
!!                 where count is the number of mappings returned by h5pget_virtual_count.
!! \param name     A buffer containing the name of the source dataset.
!! \param hdferr   \fortran_error
!! \param name_len The size of name needed to hold the source dataset name.
!!
!! See C API: @ref H5Pget_virtual_dsetname()
!!
SUBROUTINE h5pget_virtual_dsetname_f(dcpl_id, index, name, hdferr, name_len)

  IMPLICIT NONE
  INTEGER(HID_T)  , INTENT(IN)  :: dcpl_id
  INTEGER(SIZE_T) , INTENT(IN)  :: index
  CHARACTER(LEN=*), INTENT(OUT) :: name
  INTEGER, INTENT(OUT)          :: hdferr
  INTEGER(SIZE_T), OPTIONAL     :: name_len

  CHARACTER(LEN=1,KIND=C_CHAR), DIMENSION(1:LEN(name)+1), TARGET :: c_name
  TYPE(C_PTR) :: f_ptr

  INTERFACE
     INTEGER(SIZE_T) FUNCTION h5pget_virtual_dsetname(dcpl_id, index, name, size) BIND(C, NAME='H5Pget_virtual_dsetname')
       IMPORT :: HID_T, SIZE_T, C_PTR
         IMPLICIT NONE
       INTEGER(HID_T) , INTENT(IN), VALUE :: dcpl_id
       INTEGER(SIZE_T), INTENT(IN), VALUE :: index
       TYPE(C_PTR), VALUE :: name
       INTEGER(SIZE_T), INTENT(IN), VALUE :: size
     END FUNCTION h5pget_virtual_dsetname
  END INTERFACE

  hdferr = 0
  IF(PRESENT(name_len))THEN
     name_len = INT(h5pget_virtual_dsetname(dcpl_id, index, C_NULL_PTR, 0_SIZE_T), SIZE_T)
     IF(name_len.LT.0) hdferr = -1
  ELSE
     f_ptr = C_LOC(c_name(1)(1:1))

     IF(INT(h5pget_virtual_dsetname(dcpl_id, index, f_ptr, INT(LEN(name)+1,SIZE_T)), SIZE_T).LT.0)THEN
        hdferr = -1
     ELSE
        CALL HD5c2fstring(name, c_name, LEN(name,KIND=SIZE_T), LEN(name,KIND=SIZE_T)+1_SIZE_T )
     ENDIF
  ENDIF

END SUBROUTINE h5pget_virtual_dsetname_f

!>
!! \ingroup FH5P
!!
!! \brief Gets the value of the "minimize dataset headers" value which creates
!!        smaller dataset object headers when its set and no attributes are present.
!!
!! \param dcpl_id  Target dataset creation property list identifier.
!! \param minimize Value of the setting.
!! \param hdferr   \fortran_error
!!
!! See C API: @ref H5Pget_dset_no_attrs_hint()
!!
  SUBROUTINE h5pget_dset_no_attrs_hint_f(dcpl_id, minimize, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T) , INTENT(IN)              :: dcpl_id
    LOGICAL        , INTENT(OUT)             :: minimize
    INTEGER        , INTENT(OUT)             :: hdferr
    LOGICAL(C_BOOL) :: c_minimize

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_dset_no_attrs_hint_c(dcpl_id, minimize) BIND(C, NAME='H5Pget_dset_no_attrs_hint')
         IMPORT :: C_INT, HID_T, C_BOOL
         IMPLICIT NONE
         INTEGER(HID_T), INTENT(IN), VALUE :: dcpl_id
         LOGICAL(C_BOOL), INTENT(OUT) :: minimize
       END FUNCTION H5Pget_dset_no_attrs_hint_c
    END INTERFACE

    hdferr = INT(H5Pget_dset_no_attrs_hint_c(dcpl_id, c_minimize))

    ! Transfer value of C C_BOOL type to Fortran LOGICAL
    minimize = c_minimize

   END SUBROUTINE h5pget_dset_no_attrs_hint_f

!>
!! \ingroup FH5P
!!
!! \brief Sets the value of the "minimize dataset headers" value which creates
!!       smaller dataset object headers when its set and no attributes are present.
!!
!! \param dcpl_id  Target dataset creation property list identifier.
!! \param minimize Value of the setting.
!! \param hdferr   \fortran_error
!!
!! See C API: @ref H5Pset_dset_no_attrs_hint()
!!
  SUBROUTINE h5pset_dset_no_attrs_hint_f(dcpl_id, minimize, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T) , INTENT(IN)              :: dcpl_id
    LOGICAL        , INTENT(IN)              :: minimize
    INTEGER        , INTENT(OUT)             :: hdferr
    LOGICAL(C_BOOL) :: c_minimize

    INTERFACE
       INTEGER FUNCTION h5pset_dset_no_attrs_hint_c(dcpl_id, minimize) BIND(C, NAME='H5Pset_dset_no_attrs_hint')
         IMPORT :: HID_T, C_BOOL
         IMPLICIT NONE
         INTEGER(HID_T), INTENT(IN), VALUE :: dcpl_id
         LOGICAL(C_BOOL), INTENT(IN), VALUE :: minimize
       END FUNCTION h5pset_dset_no_attrs_hint_c
    END INTERFACE

    ! Transfer value of Fortran LOGICAL to C C_BOOL type
    c_minimize = HD5c_bool(minimize)

    hdferr = INT(h5pset_dset_no_attrs_hint_c(dcpl_id, c_minimize))

  END SUBROUTINE h5pset_dset_no_attrs_hint_f

!>
!! \ingroup FH5P
!!
!! \brief Set the file VOL connector (VOL_ID) for a file access property list (PLIST_ID)
!!
!! \param plist_id     Access property list identifier.
!! \param new_vol_id   VOL connector id.
!! \param hdferr       \fortran_error
!! \param new_vol_info VOL connector info.
!!
!! See C API: @ref H5Pset_vol()
!!
  SUBROUTINE h5pset_vol_f(plist_id, new_vol_id, hdferr, new_vol_info)
    IMPLICIT NONE
    INTEGER(HID_T) , INTENT(IN)   :: plist_id
    INTEGER(HID_T) , INTENT(IN)   :: new_vol_id
    INTEGER        , INTENT(OUT)  :: hdferr
    TYPE(C_PTR)    , INTENT(IN), OPTIONAL :: new_vol_info

    TYPE(C_PTR) :: new_vol_info_default

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_vol(plist_id, new_vol_id, new_vol_info) BIND(C, NAME='H5Pset_vol')
         IMPORT :: C_INT, HID_T, C_PTR
         IMPLICIT NONE
         INTEGER(HID_T), INTENT(IN), VALUE :: plist_id
         INTEGER(HID_T), INTENT(IN), VALUE :: new_vol_id
         TYPE(C_PTR)   , INTENT(IN), VALUE :: new_vol_info
       END FUNCTION H5Pset_vol
    END INTERFACE

    new_vol_info_default = C_NULL_PTR
    IF(PRESENT(new_vol_info)) new_vol_info_default=new_vol_info

    hdferr = INT(H5Pset_vol(plist_id, new_vol_id, new_vol_info_default))

  END SUBROUTINE h5pset_vol_f

!>
!! \ingroup FH5P
!!
!! \brief Get the file VOL connector (VOL_ID) for a file access property list (PLIST_ID)
!
!! \param plist_id Access property list identifier.
!! \param vol_id   VOL connector id.
!! \param hdferr   \fortran_error
!!
!! See C API: @ref H5Pget_vol_id()
!!
  SUBROUTINE h5pget_vol_id_f(plist_id, vol_id, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN)   :: plist_id
    INTEGER(HID_T), INTENT(OUT)  :: vol_id
    INTEGER       , INTENT(OUT)  :: hdferr

    INTERFACE
       INTEGER(C_INT) FUNCTION h5pget_vol_id(plist_id, vol_id) BIND(C, NAME='H5Pget_vol_id')
         IMPORT :: C_INT, HID_T, C_PTR
         IMPLICIT NONE
         INTEGER(HID_T), INTENT(IN), VALUE :: plist_id
         INTEGER(HID_T), INTENT(OUT) :: vol_id
       END FUNCTION h5pget_vol_id
    END INTERFACE

    hdferr = INT(H5Pget_vol_id(plist_id, vol_id))

  END SUBROUTINE h5pget_vol_id_f

!>
!! \ingroup FH5P
!!
!! \brief Query the capability flags for the VOL connector that will be used with this file access property list (FAPL).
!
!! \param plist_id  File access property list identifier
!! \param cap_flags Flags that indicate the VOL connector capabilities
!! \param hdferr    \fortran_error
!!
!! See C API: @ref H5Pget_vol_cap_flags()
!!
  SUBROUTINE  h5pget_vol_cap_flags_f(plist_id, cap_flags, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T)    , INTENT(IN)   :: plist_id
    INTEGER(C_INT64_T), INTENT(OUT)  :: cap_flags
    INTEGER           , INTENT(OUT)  :: hdferr

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_vol_cap_flags(plist_id, cap_flags) BIND(C, NAME='H5Pget_vol_cap_flags')
         IMPORT :: C_INT, HID_T, C_PTR, C_INT64_T
         IMPLICIT NONE
         INTEGER(HID_T), INTENT(IN), VALUE :: plist_id
         INTEGER(C_INT64_T), INTENT(OUT)   :: cap_flags
       END FUNCTION H5Pget_vol_cap_flags
    END INTERFACE

    hdferr = INT(H5Pget_vol_cap_flags(plist_id, cap_flags))

  END SUBROUTINE h5pget_vol_cap_flags_f

!>
!! \ingroup FH5P
!!
!! \brief Gets the file locking properties. File locking is mainly used to help enforce SWMR semantics.
!!
!! \param fapl_id               Target fileTarget file access property list identifier.
!! \param use_file_locking      Whether or not to use file locks.
!! \param ignore_disabled_locks Whether or not to ignore file locks when locking is disabled on a file system.
!! \param hdferr                \fortran_error
!!
!! See C API: @ref H5Pget_file_locking()
!!
  SUBROUTINE h5pget_file_locking_f(fapl_id, use_file_locking, ignore_disabled_locks, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T) , INTENT(IN)              :: fapl_id
    LOGICAL        , INTENT(OUT)             :: use_file_locking
    LOGICAL        , INTENT(OUT)             :: ignore_disabled_locks
    INTEGER        , INTENT(OUT)             :: hdferr
    LOGICAL(C_BOOL) :: c_use_flag
    LOGICAL(C_BOOL) :: c_ignore_flag

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_file_locking(fapl_id, use_file_locking, ignore_disabled_locks) &
            BIND(C, NAME='H5Pget_file_locking')
         IMPORT :: C_INT, HID_T, C_BOOL
         IMPLICIT NONE
         INTEGER(HID_T), INTENT(IN), VALUE :: fapl_id
         LOGICAL(C_BOOL), INTENT(OUT) :: use_file_locking
         LOGICAL(C_BOOL), INTENT(OUT) :: ignore_disabled_locks
       END FUNCTION H5Pget_file_locking
    END INTERFACE

    hdferr = INT(H5Pget_file_locking(fapl_id, c_use_flag, c_ignore_flag))

    ! Transfer value of C C_BOOL type to Fortran LOGICAL
    use_file_locking = c_use_flag
    ignore_disabled_locks = c_ignore_flag

   END SUBROUTINE h5pget_file_locking_f

!>
!! \ingroup FH5P
!!
!! \brief Sets the file locking properties. File locking is mainly used to help enforce SWMR semantics.
!!
!! \param fapl_id               Target file access property list identifier.
!! \param use_file_locking      Whether or not to use file locks.
!! \param ignore_disabled_locks Whether or not to ignore file locks when locking is disabled on a file system.
!! \param hdferr                \fortran_error
!!
!! See C API: @ref H5Pset_file_locking()
!!
  SUBROUTINE h5pset_file_locking_f(fapl_id, use_file_locking, ignore_disabled_locks, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T) , INTENT(IN)              :: fapl_id
    LOGICAL        , INTENT(IN)              :: use_file_locking
    LOGICAL        , INTENT(IN)              :: ignore_disabled_locks
    INTEGER        , INTENT(OUT)             :: hdferr
    LOGICAL(C_BOOL) :: c_use_flag
    LOGICAL(C_BOOL) :: c_ignore_flag

    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_file_locking(fapl_id, use_file_locking, ignore_disabled_locks) &
            BIND(C, NAME='H5Pset_file_locking')
         IMPORT :: C_INT, HID_T, C_BOOL
         IMPLICIT NONE
         INTEGER(HID_T), INTENT(IN), VALUE :: fapl_id
         LOGICAL(C_BOOL), INTENT(IN), VALUE :: use_file_locking
         LOGICAL(C_BOOL), INTENT(IN), VALUE :: ignore_disabled_locks
       END FUNCTION H5Pset_file_locking
    END INTERFACE

    ! Transfer value of Fortran LOGICAL to C C_BOOL type
    c_use_flag = HD5c_bool(use_file_locking)
    c_ignore_flag = HD5c_bool(ignore_disabled_locks)

    hdferr = INT(H5Pset_file_locking(fapl_id, c_use_flag, c_ignore_flag))

  END SUBROUTINE h5pset_file_locking_f

!>
!! \ingroup FH5P
!!
!! \brief Retrieves the cause for not performing selection or vector I/O on the last parallel I/O call.
!!
!! \param plist_id              Dataset transfer property list identifier
!! \param no_selection_io_cause	A bitwise set value indicating the relevant causes that prevented selection I/O from being performed
!! \param hdferr                \fortran_error
!!
!! See C API: @ref H5Pget_no_selection_io_cause()
!!
   SUBROUTINE h5pget_no_selection_io_cause_f(plist_id, no_selection_io_cause, hdferr)
     IMPLICIT NONE
     INTEGER(HID_T), INTENT(IN)  :: plist_id
     INTEGER       , INTENT(OUT) :: no_selection_io_cause
     INTEGER       , INTENT(OUT) :: hdferr

     INTEGER(C_INT32_T) :: c_no_selection_io_cause

     INTERFACE
        INTEGER(C_INT) FUNCTION H5Pget_no_selection_io_cause(plist_id, no_selection_io_cause) &
             BIND(C, NAME='H5Pget_no_selection_io_cause')
          IMPORT :: HID_T, C_INT, C_INT32_T
          IMPLICIT NONE
          INTEGER(HID_T)    , VALUE :: plist_id
          INTEGER(C_INT32_T)        :: no_selection_io_cause
        END FUNCTION H5Pget_no_selection_io_cause
     END INTERFACE

     hdferr = INT( H5Pget_no_selection_io_cause(plist_id, c_no_selection_io_cause))

     no_selection_io_cause = INT(c_no_selection_io_cause)

   END SUBROUTINE h5pget_no_selection_io_cause_f


!>
!! \ingroup FH5P
!!
!! \brief Sets the file space handling strategy and persisting free-space values for a file creation property list.
!!
!! \param plist_id  File creation property list identifier
!! \param strategy  The file space handling strategy to be used. See: H5F_fspace_strategy_t
!! \param persist   Indicates whether free space should be persistent or not
!! \param threshold The smallest free-space section size that the free space manager will track
!! \param hdferr    \fortran_error
!!
!! See C API: @ref H5Pset_file_space_strategy()
!!
   SUBROUTINE H5Pset_file_space_strategy_f(plist_id, strategy, persist, threshold, hdferr)
     IMPLICIT NONE
     INTEGER(HID_T)  , INTENT(IN)  :: plist_id
     INTEGER         , INTENT(IN)  :: strategy
     LOGICAL         , INTENT(IN)  :: persist
     INTEGER(HSIZE_T), INTENT(IN)  :: threshold
     INTEGER         , INTENT(OUT) :: hdferr

     LOGICAL(C_BOOL) :: c_persist

     INTERFACE
        INTEGER(C_INT) FUNCTION H5Pset_file_space_strategy(plist_id, strategy, persist, threshold) &
             BIND(C, NAME='H5Pset_file_space_strategy')
          IMPORT :: HID_T, HSIZE_T, C_INT, C_BOOL
          IMPLICIT NONE
          INTEGER(HID_T)  , VALUE :: plist_id
          INTEGER(C_INT)  , VALUE :: strategy
          LOGICAL(C_BOOL) , VALUE :: persist
          INTEGER(HSIZE_T), VALUE :: threshold
        END FUNCTION H5Pset_file_space_strategy
     END INTERFACE

     ! Transfer value of Fortran LOGICAL to C C_BOOL type
     c_persist = persist

     hdferr = INT( H5Pset_file_space_strategy(plist_id, INT(strategy, C_INT), c_persist, threshold) )

   END SUBROUTINE H5Pset_file_space_strategy_f

!>
!! \ingroup FH5P
!!
!! \brief Gets the file space handling strategy and persisting free-space values for a file creation property list.
!!
!! \param plist_id  File creation property list identifier
!! \param strategy  The file space handling strategy to be used
!! \param persist   Indicate whether free space should be persistent or not
!! \param threshold The free-space section size threshold value
!! \param hdferr    \fortran_error
!!
!! See C API: @ref H5Pget_file_space_strategy()
!!
   SUBROUTINE h5pget_file_space_strategy_f(plist_id, strategy, persist, threshold, hdferr)
     IMPLICIT NONE
     INTEGER(HID_T)  , INTENT(IN)  :: plist_id
     INTEGER         , INTENT(OUT) :: strategy
     LOGICAL         , INTENT(OUT) :: persist
     INTEGER(HSIZE_T), INTENT(OUT) :: threshold
     INTEGER         , INTENT(OUT) :: hdferr

     LOGICAL(C_BOOL) :: c_persist
     INTEGER(C_INT)  :: c_strategy

     INTERFACE
        INTEGER(C_INT) FUNCTION H5Pget_file_space_strategy(plist_id, strategy, persist, threshold) &
             BIND(C, NAME='H5Pget_file_space_strategy')
          IMPORT :: HID_T, HSIZE_T, C_INT, C_BOOL
          IMPLICIT NONE
          INTEGER(HID_T), VALUE :: plist_id
          INTEGER(C_INT)   :: strategy
          LOGICAL(C_BOOL)  :: persist
          INTEGER(HSIZE_T) :: threshold
        END FUNCTION H5Pget_file_space_strategy
     END INTERFACE


     hdferr = INT( H5Pget_file_space_strategy(plist_id, c_strategy, c_persist, threshold) )

     ! Transfer value of Fortran LOGICAL and C C_BOOL type
     persist = .FALSE.
     strategy = -1
     IF(hdferr .GE. 0)THEN
        persist = c_persist
        strategy = INT(c_strategy)
     ENDIF

   END SUBROUTINE h5pget_file_space_strategy_f

!>
!! \ingroup FH5P
!!
!! \brief Sets the file space page size for a file creation property list.
!!
!! \param prp_id   File creation property list identifier
!! \param fsp_size File space page size
!! \param hdferr   \fortran_error
!!
!! See C API: @ref H5Pset_file_space_page_size()
!!
  SUBROUTINE h5pset_file_space_page_size_f(prp_id, fsp_size, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER(HSIZE_T), INTENT(IN) :: fsp_size
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pset_file_space_page_size(prp_id, fsp_size) &
            BIND(C,NAME='H5Pset_file_space_page_size')
         IMPORT :: C_INT, HID_T, HSIZE_T
         IMPLICIT NONE
         INTEGER(HID_T)  , VALUE :: prp_id
         INTEGER(HSIZE_T), VALUE :: fsp_size
       END FUNCTION H5Pset_file_space_page_size
    END INTERFACE

    hdferr = INT(h5pset_file_space_page_size(prp_id, fsp_size))

  END SUBROUTINE h5pset_file_space_page_size_f

!>
!! \ingroup FH5P
!!
!! \brief Gets the file space page size for a file creation property list.
!!
!! \param prp_id   File creation property list identifier
!! \param fsp_size File space page size
!! \param hdferr   \fortran_error
!!
!! See C API: @ref H5Pget_file_space_page_size()
!!
  SUBROUTINE h5pget_file_space_page_size_f(prp_id, fsp_size, hdferr)
    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN) :: prp_id
    INTEGER(HSIZE_T), INTENT(OUT) :: fsp_size
    INTEGER, INTENT(OUT) :: hdferr
    INTERFACE
       INTEGER(C_INT) FUNCTION H5Pget_file_space_page_size(prp_id, fsp_size) &
            BIND(C,NAME='H5Pget_file_space_page_size')
         IMPORT :: C_INT, HID_T, HSIZE_T
         IMPLICIT NONE
         INTEGER(HID_T), VALUE :: prp_id
         INTEGER(HSIZE_T)      :: fsp_size
       END FUNCTION H5Pget_file_space_page_size
    END INTERFACE

    hdferr = INT(h5pget_file_space_page_size(prp_id, fsp_size))

  END SUBROUTINE h5pget_file_space_page_size_f
!>
!! \ingroup FH5P
!!
!! \brief Retrieves the type(s) of I/O that HDF5 actually performed on raw data
!!        during the last I/O call.
!!
!! \param plist_id                 File creation property list identifier
!! \param actual_selection_io_mode A bitwise set value indicating the type(s) of I/O performed
!! \param hdferr                   \fortran_error
!!
!! See C API: @ref H5Pget_actual_selection_io_mode()
!!
  SUBROUTINE h5pget_actual_selection_io_mode_f(plist_id, actual_selection_io_mode, hdferr)

    IMPLICIT NONE
    INTEGER(HID_T), INTENT(IN)  :: plist_id
    INTEGER       , INTENT(OUT) :: actual_selection_io_mode
    INTEGER       , INTENT(OUT) :: hdferr

    INTEGER(C_INT32_T) :: c_actual_selection_io_mode

    INTERFACE
        INTEGER(C_INT) FUNCTION H5Pget_actual_selection_io_mode(plist_id, actual_selection_io_mode) &
             BIND(C, NAME='H5Pget_actual_selection_io_mode')
          IMPORT :: HID_T, C_INT32_T, C_INT
          IMPLICIT NONE
          INTEGER(HID_T), VALUE :: plist_id
          INTEGER(C_INT32_T)    :: actual_selection_io_mode
        END FUNCTION H5Pget_actual_selection_io_mode
     END INTERFACE

     hdferr = INT(H5Pget_actual_selection_io_mode(plist_id, c_actual_selection_io_mode))

     actual_selection_io_mode = INT(c_actual_selection_io_mode)

   END SUBROUTINE h5pget_actual_selection_io_mode_f

END MODULE H5P

