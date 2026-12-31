!****h* ROBODoc/H5fortkit
!
! NAME
!  MODULE H5fortkit
!
! FILE
!  fortran/src/H5fortkit.F90
!
! PURPOSE
!  Routines to deal with C-FORTRAN issues.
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
!*****
MODULE H5fortkit

  USE, INTRINSIC :: ISO_C_BINDING, ONLY : C_BOOL, C_INT8_T
  USE H5FORTRAN_TYPES, ONLY : SIZE_T, HSIZE_T

CONTAINS

!****if* H5fortkit/HD5c2fstring
! NAME
!  HD5c2fstring
! INPUTS
!  cstring  -  C string stored as a string array of size 'len' of string size LEN=1
!  f_len    -  length of Fortran string
!  c_len    -  length of C array
! OUTPUT
!   fstring -  Fortran string LEN=1
! PURPOSE
!   Copies a C array of strings having a length of one to a fortran string and removes the C Null
!   terminator. The Null terminator is returned from C when calling the C APIs directly.
!
!   The fortran standard does not allow C_LOC to be used on a character string of
!   length greater than one, which is why we use the array of characters instead.
!
! SOURCE
  SUBROUTINE HD5c2fstring(fstring,cstring,f_len,c_len)
!*****
    IMPLICIT NONE

    INTEGER(SIZE_T) :: i
    INTEGER(SIZE_T) :: f_len
    INTEGER(SIZE_T) :: c_len
    CHARACTER(*)    :: fstring
    CHARACTER(LEN=1), DIMENSION(1:c_len) :: cstring

    INTEGER(SIZE_T) :: f_len_max

    fstring = ''
    f_len_max = LEN(fstring, KIND=SIZE_T)
    DO i = 1, c_len
       IF (i .GT. f_len_max) EXIT
       IF (i .GT. f_len) EXIT
       IF (cstring(i)(1:1)==CHAR(0)) EXIT
       fstring(i:i) = cstring(i)(1:1)
    END DO

  END SUBROUTINE HD5c2fstring

!****if* H5fortkit/HD5c_bool
! NAME
!  HD5c_bool
! INPUTS
!  flag - Fortran logical
! PURPOSE
!   Returns flag as a C bool to pass to a C function by value.
!
!   C requires a true bool to be exactly one, but a compiler is free to
!   represent .TRUE. differently (Intel uses all bits set by default), and
!   C code that does arithmetic on such a value misbehaves.
!
! SOURCE
  PURE FUNCTION HD5c_bool(flag) RESULT(c_flag)
!*****
    IMPLICIT NONE
    LOGICAL, INTENT(IN) :: flag
    LOGICAL(C_BOOL) :: c_flag

    IF(flag)THEN
       c_flag = TRANSFER(1_C_INT8_T, c_flag)
    ELSE
       c_flag = TRANSFER(0_C_INT8_T, c_flag)
    ENDIF

  END FUNCTION HD5c_bool

!****if* H5fortkit/HD5reverse
! NAME
!  HD5reverse
! INPUTS
!  n     - number of elements
!  shift - value added to every element
! INPUT/OUTPUT
!  a     - array to reverse in place
! PURPOSE
!   Reverses a list of dimensions or coordinates in place, converting between
!   the C and Fortran orderings, and adds shift to convert between zero- and
!   one-based values.
!
! SOURCE
  PURE SUBROUTINE HD5reverse(a, n, shift)
!*****
    IMPLICIT NONE
    INTEGER, INTENT(IN) :: n
    INTEGER(HSIZE_T), DIMENSION(n), INTENT(INOUT) :: a
    INTEGER(HSIZE_T), INTENT(IN) :: shift

    INTEGER :: i
    INTEGER(HSIZE_T) :: tmp

    DO i = 1, n/2
       tmp = a(i)
       a(i) = a(n-i+1) + shift
       a(n-i+1) = tmp + shift
    ENDDO
    IF(MOD(n,2) .EQ. 1) a(n/2+1) = a(n/2+1) + shift

  END SUBROUTINE HD5reverse

END MODULE H5fortkit
