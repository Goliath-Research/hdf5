! Confirms that Fortran variable-length string reads reject a dataset
! selection whose point count differs from the caller element count.
!
! h5dread_vl_string_c sizes an internal pointer array from dims(2) and then
! calls H5Dread with the caller dataspace. The default dataspace is H5S_ALL,
! so the read writes one string pointer per file element. These cases must
! return an error and must not touch memory outside that pointer array.
! A matching count, including a hyperslab whose selection equals the caller
! count, must still succeed.
!
! The same missing comparison is covered for the variable-length string,
! integer, and real writers, and for dataset-region reference reads and
! writes, which also size an internal buffer from the caller count.
!
! Build and run with AddressSanitizer (see the test pull request). Leak
! detection must stay off: the success path reclaims through H5S_ALL and
! that leak is not this check. malloc_fill_byte makes a short selection's
! unread pointer slots invalid, so a copy loop that still walks every
! caller slot faults instead of looking like success.

PROGRAM tH5Dvl_string_bounds
  USE HDF5
  IMPLICIT NONE

  CHARACTER(LEN=64) :: which
  INTEGER :: failures, arglen, err

  failures = 0
  CALL h5open_f(err)
  IF (err /= 0) THEN
     WRITE(*,*) 'h5open_f failed', err
     STOP 1
  END IF

  IF (COMMAND_ARGUMENT_COUNT() == 0) THEN
     which = 'all'
  ELSE
     CALL GET_COMMAND_ARGUMENT(1, which, arglen)
  END IF

  IF (which == 'all' .OR. which == 'string_read_match') &
       CALL string_read_match(failures)
  IF (which == 'all' .OR. which == 'string_read_longer_default') &
       CALL string_read_longer_default(failures)
  IF (which == 'all' .OR. which == 'string_read_shorter_default') &
       CALL string_read_shorter_default(failures)
  IF (which == 'all' .OR. which == 'string_read_hyperslab_match') &
       CALL string_read_hyperslab_match(failures)
  IF (which == 'all' .OR. which == 'string_read_explicit_longer') &
       CALL string_read_explicit_longer(failures)
  IF (which == 'all' .OR. which == 'string_read_explicit_shorter') &
       CALL string_read_explicit_shorter(failures)
  IF (which == 'all' .OR. which == 'string_write_longer') &
       CALL string_write_longer(failures)
  IF (which == 'all' .OR. which == 'integer_write_longer') &
       CALL integer_write_longer(failures)
  IF (which == 'all' .OR. which == 'real_write_longer') &
       CALL real_write_longer(failures)
  IF (which == 'all' .OR. which == 'refreg_read_longer') &
       CALL refreg_read_longer(failures)
  IF (which == 'all' .OR. which == 'refreg_write_longer') &
       CALL refreg_write_longer(failures)

  IF (which /= 'all' .AND. which /= 'string_read_match' .AND. &
       which /= 'string_read_longer_default' .AND. &
       which /= 'string_read_shorter_default' .AND. &
       which /= 'string_read_hyperslab_match' .AND. &
       which /= 'string_read_explicit_longer' .AND. &
       which /= 'string_read_explicit_shorter' .AND. &
       which /= 'string_write_longer' .AND. &
       which /= 'integer_write_longer' .AND. &
       which /= 'real_write_longer' .AND. &
       which /= 'refreg_read_longer' .AND. &
       which /= 'refreg_write_longer') THEN
     WRITE(*,*) 'unknown case: ', TRIM(which)
     STOP 2
  END IF

  IF (failures /= 0) THEN
     WRITE(*,*) failures, ' case(s) failed'
     STOP 1
  END IF
  WRITE(*,*) 'passed: ', TRIM(which)

CONTAINS

  SUBROUTINE require(label, status)
    CHARACTER(LEN=*), INTENT(IN) :: label
    INTEGER, INTENT(IN) :: status
    IF (status /= 0) THEN
       WRITE(*,*) 'setup failed: ', label, status
       STOP 1
    END IF
  END SUBROUTINE require

  SUBROUTINE expect_error(label, status, failures)
    CHARACTER(LEN=*), INTENT(IN) :: label
    INTEGER, INTENT(IN) :: status
    INTEGER, INTENT(INOUT) :: failures
    IF (status == 0) THEN
       WRITE(*,*) 'FAIL ', label, ': returned success for a count mismatch'
       failures = failures + 1
    ELSE
       WRITE(*,*) 'ok   ', label
    END IF
  END SUBROUTINE expect_error

  SUBROUTINE create_string_file(path, n, file_id, dset_id)
    CHARACTER(LEN=*), INTENT(IN) :: path
    INTEGER, INTENT(IN) :: n
    INTEGER(HID_T), INTENT(OUT) :: file_id, dset_id
    INTEGER(HID_T) :: space
    INTEGER(HSIZE_T), DIMENSION(1) :: dims
    INTEGER(HSIZE_T), DIMENSION(2) :: wdims
    CHARACTER(LEN=8), ALLOCATABLE :: strs(:)
    INTEGER(SIZE_T), ALLOCATABLE :: lens(:)
    INTEGER :: i, status

    dims(1) = INT(n, HSIZE_T)
    CALL h5fcreate_f(path, H5F_ACC_TRUNC_F, file_id, status)
    CALL require('h5fcreate_f '//path, status)
    CALL h5screate_simple_f(1, dims, space, status)
    CALL require('h5screate_simple_f', status)
    CALL h5dcreate_f(file_id, 'strings', H5T_STRING, space, dset_id, status)
    CALL require('h5dcreate_f', status)

    ALLOCATE(strs(n), lens(n))
    DO i = 1, n
       strs(i) = ACHAR(64 + i)
       lens(i) = 1
    END DO
    wdims(1) = 8
    wdims(2) = INT(n, HSIZE_T)
    CALL h5dwrite_vl_f(dset_id, H5T_STRING, strs, wdims, lens, status)
    CALL require('matching h5dwrite_vl_f', status)
    CALL h5sclose_f(space, status)
    CALL require('h5sclose_f', status)
  END SUBROUTINE create_string_file

  SUBROUTINE string_read_match(failures)
    INTEGER, INTENT(INOUT) :: failures
    INTEGER(HID_T) :: file_id, dset_id
    INTEGER(HSIZE_T), DIMENSION(2) :: rdims
    CHARACTER(LEN=8), DIMENSION(2) :: out
    INTEGER(SIZE_T), DIMENSION(2) :: slen
    INTEGER :: status

    WRITE(*,*) 'RUN string_read_match'
    CALL create_string_file('vl_string_match.h5', 2, file_id, dset_id)
    rdims(1) = 8
    rdims(2) = 2
    out = ''
    CALL h5dread_vl_f(dset_id, H5T_STRING, out, rdims, slen, status)
    IF (status /= 0) THEN
       WRITE(*,*) 'FAIL string_read_match: matching count was rejected', status
       failures = failures + 1
    ELSE IF (slen(1) /= 1 .OR. slen(2) /= 1 .OR. &
         out(1)(1:1) /= 'A' .OR. out(2)(1:1) /= 'B') THEN
       WRITE(*,*) 'FAIL string_read_match: data mismatch ', out(1), out(2), slen
       failures = failures + 1
    ELSE
       WRITE(*,*) 'ok   string_read_match'
    END IF
    CALL h5dclose_f(dset_id, status)
    CALL h5fclose_f(file_id, status)
  END SUBROUTINE string_read_match

  SUBROUTINE string_read_longer_default(failures)
    INTEGER, INTENT(INOUT) :: failures
    INTEGER(HID_T) :: file_id, dset_id
    INTEGER(HSIZE_T), DIMENSION(2) :: rdims
    CHARACTER(LEN=8), DIMENSION(1) :: out
    INTEGER(SIZE_T), DIMENSION(1) :: slen
    INTEGER :: status

    WRITE(*,*) 'RUN string_read_longer_default'
    CALL create_string_file('vl_string_longer.h5', 8, file_id, dset_id)
    rdims(1) = 8
    rdims(2) = 1
    out = 'Z'
    CALL h5dread_vl_f(dset_id, H5T_STRING, out, rdims, slen, status)
    CALL expect_error('string_read_longer_default', status, failures)
    IF (status /= 0 .AND. out(1) /= 'ZZZZZZZZ') THEN
       WRITE(*,*) 'FAIL string_read_longer_default: wrote the caller buffer before refusing'
       failures = failures + 1
    END IF
    CALL h5dclose_f(dset_id, status)
    CALL h5fclose_f(file_id, status)
  END SUBROUTINE string_read_longer_default

  SUBROUTINE string_read_shorter_default(failures)
    INTEGER, INTENT(INOUT) :: failures
    INTEGER(HID_T) :: file_id, dset_id
    INTEGER(HSIZE_T), DIMENSION(2) :: rdims
    CHARACTER(LEN=8), DIMENSION(4) :: out
    INTEGER(SIZE_T), DIMENSION(4) :: slen
    INTEGER :: status

    WRITE(*,*) 'RUN string_read_shorter_default'
    CALL create_string_file('vl_string_shorter.h5', 1, file_id, dset_id)
    rdims(1) = 8
    rdims(2) = 4
    out = 'Z'
    slen = 0
    CALL h5dread_vl_f(dset_id, H5T_STRING, out, rdims, slen, status)
    CALL expect_error('string_read_shorter_default', status, failures)
    IF (status /= 0 .AND. ANY(out /= 'ZZZZZZZZ')) THEN
       WRITE(*,*) 'FAIL string_read_shorter_default: wrote the caller buffer before refusing'
       failures = failures + 1
    END IF
    CALL h5dclose_f(dset_id, status)
    CALL h5fclose_f(file_id, status)
  END SUBROUTINE string_read_shorter_default

  SUBROUTINE string_read_hyperslab_match(failures)
    INTEGER, INTENT(INOUT) :: failures
    INTEGER(HID_T) :: file_id, dset_id, file_space, mem_space
    INTEGER(HSIZE_T), DIMENSION(1) :: start, nblock, mem_dims
    INTEGER(HSIZE_T), DIMENSION(2) :: rdims
    CHARACTER(LEN=8), DIMENSION(2) :: out
    INTEGER(SIZE_T), DIMENSION(2) :: slen
    INTEGER :: status

    WRITE(*,*) 'RUN string_read_hyperslab_match'
    CALL create_string_file('vl_string_slab.h5', 8, file_id, dset_id)
    CALL h5dget_space_f(dset_id, file_space, status)
    CALL require('h5dget_space_f', status)
    start(1) = 2
    nblock(1) = 2
    CALL h5sselect_hyperslab_f(file_space, H5S_SELECT_SET_F, start, nblock, status)
    CALL require('h5sselect_hyperslab_f', status)
    mem_dims(1) = 2
    CALL h5screate_simple_f(1, mem_dims, mem_space, status)
    CALL require('h5screate_simple_f mem', status)

    rdims(1) = 8
    rdims(2) = 2
    CALL h5dread_vl_f(dset_id, H5T_STRING, out, rdims, slen, status, &
         mem_space_id=mem_space, file_space_id=file_space)
    IF (status /= 0) THEN
       WRITE(*,*) 'FAIL string_read_hyperslab_match: matching hyperslab was rejected', status
       failures = failures + 1
    ELSE IF (slen(1) /= 1 .OR. slen(2) /= 1 .OR. &
         out(1)(1:1) /= 'C' .OR. out(2)(1:1) /= 'D') THEN
       WRITE(*,*) 'FAIL string_read_hyperslab_match: data mismatch ', out(1), out(2)
       failures = failures + 1
    ELSE
       WRITE(*,*) 'ok   string_read_hyperslab_match'
    END IF
    CALL h5sclose_f(mem_space, status)
    CALL h5sclose_f(file_space, status)
    CALL h5dclose_f(dset_id, status)
    CALL h5fclose_f(file_id, status)
  END SUBROUTINE string_read_hyperslab_match

  SUBROUTINE string_read_explicit_longer(failures)
    INTEGER, INTENT(INOUT) :: failures
    INTEGER(HID_T) :: file_id, dset_id, file_space, mem_space
    INTEGER(HSIZE_T), DIMENSION(1) :: mem_dims
    INTEGER(HSIZE_T), DIMENSION(2) :: rdims
    CHARACTER(LEN=8), DIMENSION(1) :: out
    INTEGER(SIZE_T), DIMENSION(1) :: slen
    INTEGER :: status

    WRITE(*,*) 'RUN string_read_explicit_longer'
    CALL create_string_file('vl_string_explicit_long.h5', 8, file_id, dset_id)
    CALL h5dget_space_f(dset_id, file_space, status)
    CALL require('h5dget_space_f', status)
    mem_dims(1) = 8
    CALL h5screate_simple_f(1, mem_dims, mem_space, status)
    CALL require('h5screate_simple_f mem', status)
    rdims(1) = 8
    rdims(2) = 1
    out = 'Z'
    CALL h5dread_vl_f(dset_id, H5T_STRING, out, rdims, slen, status, &
         mem_space_id=mem_space, file_space_id=file_space)
    CALL expect_error('string_read_explicit_longer', status, failures)
    IF (status /= 0 .AND. out(1) /= 'ZZZZZZZZ') THEN
       WRITE(*,*) 'FAIL string_read_explicit_longer: wrote the caller buffer before refusing'
       failures = failures + 1
    END IF
    CALL h5sclose_f(mem_space, status)
    CALL h5sclose_f(file_space, status)
    CALL h5dclose_f(dset_id, status)
    CALL h5fclose_f(file_id, status)
  END SUBROUTINE string_read_explicit_longer

  SUBROUTINE string_read_explicit_shorter(failures)
    INTEGER, INTENT(INOUT) :: failures
    INTEGER(HID_T) :: file_id, dset_id, file_space, mem_space
    INTEGER(HSIZE_T), DIMENSION(1) :: start, nblock, mem_dims
    INTEGER(HSIZE_T), DIMENSION(2) :: rdims
    CHARACTER(LEN=8), DIMENSION(4) :: out
    INTEGER(SIZE_T), DIMENSION(4) :: slen
    INTEGER :: status

    WRITE(*,*) 'RUN string_read_explicit_shorter'
    CALL create_string_file('vl_string_explicit_short.h5', 8, file_id, dset_id)
    CALL h5dget_space_f(dset_id, file_space, status)
    CALL require('h5dget_space_f', status)
    start(1) = 0
    nblock(1) = 1
    CALL h5sselect_hyperslab_f(file_space, H5S_SELECT_SET_F, start, nblock, status)
    CALL require('h5sselect_hyperslab_f', status)
    mem_dims(1) = 1
    CALL h5screate_simple_f(1, mem_dims, mem_space, status)
    CALL require('h5screate_simple_f mem', status)
    rdims(1) = 8
    rdims(2) = 4
    out = 'Z'
    CALL h5dread_vl_f(dset_id, H5T_STRING, out, rdims, slen, status, &
         mem_space_id=mem_space, file_space_id=file_space)
    CALL expect_error('string_read_explicit_shorter', status, failures)
    IF (status /= 0 .AND. ANY(out /= 'ZZZZZZZZ')) THEN
       WRITE(*,*) 'FAIL string_read_explicit_shorter: wrote the caller buffer before refusing'
       failures = failures + 1
    END IF
    CALL h5sclose_f(mem_space, status)
    CALL h5sclose_f(file_space, status)
    CALL h5dclose_f(dset_id, status)
    CALL h5fclose_f(file_id, status)
  END SUBROUTINE string_read_explicit_shorter

  SUBROUTINE string_write_longer(failures)
    INTEGER, INTENT(INOUT) :: failures
    INTEGER(HID_T) :: file_id, dset_id
    INTEGER(HSIZE_T), DIMENSION(2) :: wdims
    CHARACTER(LEN=8), DIMENSION(1) :: one
    INTEGER(SIZE_T), DIMENSION(1) :: one_len
    INTEGER :: status

    WRITE(*,*) 'RUN string_write_longer'
    CALL create_string_file('vl_string_write.h5', 8, file_id, dset_id)
    one(1) = 'Q'
    one_len(1) = 1
    wdims(1) = 8
    wdims(2) = 1
    CALL h5dwrite_vl_f(dset_id, H5T_STRING, one, wdims, one_len, status)
    CALL expect_error('string_write_longer', status, failures)
    CALL h5dclose_f(dset_id, status)
    CALL h5fclose_f(file_id, status)
  END SUBROUTINE string_write_longer

  SUBROUTINE integer_write_longer(failures)
    INTEGER, INTENT(INOUT) :: failures
    INTEGER(HID_T) :: file_id, space, vltype, dset_id
    INTEGER(HSIZE_T), DIMENSION(1) :: dims
    INTEGER(HSIZE_T), DIMENSION(2) :: wdims
    INTEGER, DIMENSION(3, 1) :: buf
    INTEGER(SIZE_T), DIMENSION(1) :: lens
    INTEGER :: status

    WRITE(*,*) 'RUN integer_write_longer'
    CALL h5fcreate_f('vl_int_write.h5', H5F_ACC_TRUNC_F, file_id, status)
    CALL require('h5fcreate_f', status)
    dims(1) = 4
    CALL h5screate_simple_f(1, dims, space, status)
    CALL require('h5screate_simple_f', status)
    CALL h5tvlen_create_f(H5T_NATIVE_INTEGER, vltype, status)
    CALL require('h5tvlen_create_f', status)
    CALL h5dcreate_f(file_id, 'ints', vltype, space, dset_id, status)
    CALL require('h5dcreate_f', status)
    buf(:, 1) = (/7, 8, 9/)
    lens(1) = 2
    wdims(1) = 3
    wdims(2) = 1
    CALL h5dwrite_vl_f(dset_id, vltype, buf, wdims, lens, status)
    CALL expect_error('integer_write_longer', status, failures)
    CALL h5dclose_f(dset_id, status)
    CALL h5tclose_f(vltype, status)
    CALL h5sclose_f(space, status)
    CALL h5fclose_f(file_id, status)
  END SUBROUTINE integer_write_longer

  SUBROUTINE real_write_longer(failures)
    INTEGER, INTENT(INOUT) :: failures
    INTEGER(HID_T) :: file_id, space, vltype, dset_id
    INTEGER(HSIZE_T), DIMENSION(1) :: dims
    INTEGER(HSIZE_T), DIMENSION(2) :: wdims
    REAL, DIMENSION(3, 1) :: buf
    INTEGER(SIZE_T), DIMENSION(1) :: lens
    INTEGER :: status

    WRITE(*,*) 'RUN real_write_longer'
    CALL h5fcreate_f('vl_real_write.h5', H5F_ACC_TRUNC_F, file_id, status)
    CALL require('h5fcreate_f', status)
    dims(1) = 4
    CALL h5screate_simple_f(1, dims, space, status)
    CALL require('h5screate_simple_f', status)
    CALL h5tvlen_create_f(H5T_NATIVE_REAL, vltype, status)
    CALL require('h5tvlen_create_f', status)
    CALL h5dcreate_f(file_id, 'reals', vltype, space, dset_id, status)
    CALL require('h5dcreate_f', status)
    buf(:, 1) = (/1.5, 2.5, 3.5/)
    lens(1) = 2
    wdims(1) = 3
    wdims(2) = 1
    CALL h5dwrite_vl_f(dset_id, vltype, buf, wdims, lens, status)
    CALL expect_error('real_write_longer', status, failures)
    CALL h5dclose_f(dset_id, status)
    CALL h5tclose_f(vltype, status)
    CALL h5sclose_f(space, status)
    CALL h5fclose_f(file_id, status)
  END SUBROUTINE real_write_longer

  SUBROUTINE make_region_file(path, file_id, dsetr_id)
    CHARACTER(LEN=*), INTENT(IN) :: path
    INTEGER(HID_T), INTENT(OUT) :: file_id, dsetr_id
    INTEGER(HID_T) :: space_id, spacer_id, dsetv_id
    INTEGER(HSIZE_T), DIMENSION(2) :: dims, data_dims, ref_dim
    INTEGER(HSIZE_T), DIMENSION(1) :: dimsr
    INTEGER(HSIZE_T), DIMENSION(2) :: start, nblock
    INTEGER, DIMENSION(2, 9) :: data
    TYPE(hdset_reg_ref_t_f), DIMENSION(2) :: ref
    INTEGER :: status

    dims = (/2_HSIZE_T, 9_HSIZE_T/)
    dimsr(1) = 2
    data = RESHAPE((/1, 1, 1, 2, 2, 2, 3, 3, 3, 4, 4, 4, 5, 5, 5, 6, 6, 6/), (/2, 9/))
    CALL h5fcreate_f(path, H5F_ACC_TRUNC_F, file_id, status)
    CALL require('h5fcreate_f '//path, status)
    CALL h5screate_simple_f(1, dimsr, spacer_id, status)
    CALL require('h5screate_simple_f refs', status)
    CALL h5screate_simple_f(2, dims, space_id, status)
    CALL require('h5screate_simple_f matrix', status)
    CALL h5dcreate_f(file_id, 'MATRIX', H5T_NATIVE_INTEGER, space_id, dsetv_id, status)
    CALL require('h5dcreate_f MATRIX', status)
    data_dims = dims
    CALL h5dwrite_f(dsetv_id, H5T_NATIVE_INTEGER, data, data_dims, status)
    CALL require('h5dwrite_f MATRIX', status)
    CALL h5dclose_f(dsetv_id, status)
    CALL require('h5dclose_f MATRIX', status)

    CALL h5dcreate_f(file_id, 'REGION_REFERENCES', H5T_STD_REF_DSETREG, spacer_id, dsetr_id, status)
    CALL require('h5dcreate_f refs', status)
    start = (/0_HSIZE_T, 0_HSIZE_T/)
    nblock = (/2_HSIZE_T, 3_HSIZE_T/)
    CALL h5sselect_hyperslab_f(space_id, H5S_SELECT_SET_F, start, nblock, status)
    CALL require('h5sselect_hyperslab_f', status)
    ref(1)%ref(:) = 0
    CALL h5rcreate_f(file_id, 'MATRIX', space_id, ref(1), status)
    CALL require('h5rcreate_f 1', status)
    start = (/0_HSIZE_T, 3_HSIZE_T/)
    CALL h5sselect_hyperslab_f(space_id, H5S_SELECT_SET_F, start, nblock, status)
    CALL require('h5sselect_hyperslab_f 2', status)
    ref(2)%ref(:) = 0
    CALL h5rcreate_f(file_id, 'MATRIX', space_id, ref(2), status)
    CALL require('h5rcreate_f 2', status)
    ref_dim(1) = 2
    ref_dim(2) = 0
    CALL h5dwrite_f(dsetr_id, H5T_STD_REF_DSETREG, ref, ref_dim, status)
    CALL require('matching region write', status)
    CALL h5sclose_f(space_id, status)
    CALL h5sclose_f(spacer_id, status)
  END SUBROUTINE make_region_file

  SUBROUTINE refreg_read_longer(failures)
    INTEGER, INTENT(INOUT) :: failures
    INTEGER(HID_T) :: file_id, dsetr_id
    INTEGER(HSIZE_T), DIMENSION(1) :: ref_dim
    TYPE(hdset_reg_ref_t_f), DIMENSION(1) :: ref_out
    INTEGER :: status

    WRITE(*,*) 'RUN refreg_read_longer'
    CALL make_region_file('vl_refreg_read.h5', file_id, dsetr_id)
    ref_dim(1) = 1
    ref_out(1)%ref(:) = 0
    CALL h5dread_f(dsetr_id, H5T_STD_REF_DSETREG, ref_out, ref_dim, status)
    CALL expect_error('refreg_read_longer', status, failures)
    CALL h5dclose_f(dsetr_id, status)
    CALL h5fclose_f(file_id, status)
  END SUBROUTINE refreg_read_longer

  SUBROUTINE refreg_write_longer(failures)
    INTEGER, INTENT(INOUT) :: failures
    INTEGER(HID_T) :: file_id, dsetr_id
    INTEGER(HSIZE_T), DIMENSION(1) :: ref_dim
    TYPE(hdset_reg_ref_t_f), DIMENSION(1) :: ref
    INTEGER :: status

    WRITE(*,*) 'RUN refreg_write_longer'
    CALL make_region_file('vl_refreg_write.h5', file_id, dsetr_id)
    ref_dim(1) = 1
    ref(1)%ref(:) = 0
    CALL h5dwrite_f(dsetr_id, H5T_STD_REF_DSETREG, ref, ref_dim, status)
    CALL expect_error('refreg_write_longer', status, failures)
    CALL h5dclose_f(dsetr_id, status)
    CALL h5fclose_f(file_id, status)
  END SUBROUTINE refreg_write_longer

END PROGRAM tH5Dvl_string_bounds
