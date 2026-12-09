! Tests for the Fortran dataset reference readers and writers.
!
! h5dread_f / h5dwrite_f for dataset-region references size a temporary
! reference buffer from the caller element count (dims(1)), then perform
! the transfer with the dataspace selection. The default selection is the
! whole dataset. The same count is ignored for object references, where
! the caller array itself is the transfer buffer.
!
! A selection with more points than the caller array must fail before any
! read or write touches memory outside that array. A selection that fits
! must still transfer those points, including when the dataset extent is
! larger than the array. These tests fail while the library uses the
! selection size instead of the caller count.
!
! Build the Fortran library with AddressSanitizer and run:
!   ASAN_OPTIONS=halt_on_error=1:abort_on_error=1:detect_leaks=0 \
!     ./tH5Dregref_count
! ASan is required: a fix that writes or reads past the temporary buffer
! and only then returns an error still fails this program.

PROGRAM tH5Dregref_count
  USE HDF5
  IMPLICIT NONE

  INTEGER :: nfail
  INTEGER :: argc
  INTEGER :: iarg
  INTEGER :: error
  CHARACTER(LEN=64) :: arg

  nfail = 0
  CALL h5open_f(error)
  IF (error /= 0) THEN
     WRITE (*, *) 'FAIL h5open_f ', error
     STOP 1
  END IF
  ! Expected refusals are part of the test. Keep the error stack quiet.
  CALL h5eset_auto_f(0, error)

  argc = COMMAND_ARGUMENT_COUNT()
  IF (argc == 0) THEN
     CALL run('regref_read_match')
     CALL run('regref_read_partial')
     CALL run('regref_write_match')
     CALL run('regref_write_partial')
     CALL run('objref_read_match')
     CALL run('objref_write_match')
     CALL run('regref_read_default')
     CALL run('regref_read_rank2')
     CALL run('regref_read_file_selection')
     CALL run('regref_read_mem_selection')
     CALL run('regref_write_default')
     CALL run('regref_write_file_selection')
     CALL run('objref_read_default')
     CALL run('objref_read_rank2')
     CALL run('objref_write_default')
     CALL run('objref_write_file_selection')
  ELSE
     DO iarg = 1, argc
        CALL GET_COMMAND_ARGUMENT(iarg, arg)
        CALL run(TRIM(arg))
     END DO
  END IF

  CALL h5close_f(error)
  IF (nfail /= 0) THEN
     WRITE (*, *) nfail, ' test(s) failed'
     STOP 1
  END IF
  WRITE (*, *) 'All reference element-count tests passed'
  STOP 0

CONTAINS

  SUBROUTINE run(name)
    CHARACTER(LEN=*), INTENT(IN) :: name

    SELECT CASE (name)
    CASE ('regref_read_match')
       CALL regref_read_match()
    CASE ('regref_read_partial')
       CALL regref_read_partial()
    CASE ('regref_read_default')
       CALL regref_read_default()
    CASE ('regref_read_rank2')
       CALL regref_read_rank2()
    CASE ('regref_read_file_selection')
       CALL regref_read_file_selection()
    CASE ('regref_read_mem_selection')
       CALL regref_read_mem_selection()
    CASE ('regref_write_match')
       CALL regref_write_match()
    CASE ('regref_write_partial')
       CALL regref_write_partial()
    CASE ('regref_write_default')
       CALL regref_write_default()
    CASE ('regref_write_file_selection')
       CALL regref_write_file_selection()
    CASE ('objref_read_match')
       CALL objref_read_match()
    CASE ('objref_read_default')
       CALL objref_read_default()
    CASE ('objref_read_rank2')
       CALL objref_read_rank2()
    CASE ('objref_write_match')
       CALL objref_write_match()
    CASE ('objref_write_default')
       CALL objref_write_default()
    CASE ('objref_write_file_selection')
       CALL objref_write_file_selection()
    CASE DEFAULT
       WRITE (*, *) 'FAIL unknown test ', name
       nfail = nfail + 1
    END SELECT
  END SUBROUTINE run

  SUBROUTINE note_pass(name)
    CHARACTER(LEN=*), INTENT(IN) :: name
    WRITE (*, *) 'PASS ', name
    FLUSH (6)
  END SUBROUTINE note_pass

  SUBROUTINE note_fail(name, detail)
    CHARACTER(LEN=*), INTENT(IN) :: name
    CHARACTER(LEN=*), INTENT(IN) :: detail
    WRITE (*, *) 'FAIL ', name, ' ', detail
    FLUSH (6)
    nfail = nfail + 1
  END SUBROUTINE note_fail

  LOGICAL FUNCTION reg_same(a, b)
    TYPE(hdset_reg_ref_t_f), INTENT(IN) :: a
    TYPE(hdset_reg_ref_t_f), INTENT(IN) :: b
    reg_same = ALL(a%ref == b%ref)
  END FUNCTION reg_same

  SUBROUTINE mark_reg(buf)
    TYPE(hdset_reg_ref_t_f), INTENT(INOUT) :: buf(:)
    INTEGER :: i
    DO i = 1, SIZE(buf)
       buf(i)%ref = -1
    END DO
  END SUBROUTINE mark_reg

  LOGICAL FUNCTION reg_marked(buf)
    TYPE(hdset_reg_ref_t_f), INTENT(IN) :: buf(:)
    INTEGER :: i
    reg_marked = .TRUE.
    DO i = 1, SIZE(buf)
       IF (ANY(buf(i)%ref /= -1)) reg_marked = .FALSE.
    END DO
  END FUNCTION reg_marked

  SUBROUTINE mark_obj(buf)
    TYPE(hobj_ref_t_f), INTENT(INOUT) :: buf(:)
    INTEGER :: i
    DO i = 1, SIZE(buf)
       buf(i)%ref = -1
    END DO
  END SUBROUTINE mark_obj

  LOGICAL FUNCTION obj_marked(buf)
    TYPE(hobj_ref_t_f), INTENT(IN) :: buf(:)
    INTEGER :: i
    obj_marked = .TRUE.
    DO i = 1, SIZE(buf)
       IF (buf(i)%ref /= -1) obj_marked = .FALSE.
    END DO
  END FUNCTION obj_marked

  SUBROUTINE expect_refuse_reg(name, error, buf)
    CHARACTER(LEN=*), INTENT(IN) :: name
    INTEGER, INTENT(IN) :: error
    TYPE(hdset_reg_ref_t_f), INTENT(IN) :: buf(:)
    IF (error >= 0) THEN
       CALL note_fail(name, 'accepted a selection larger than the caller array')
    ELSE IF (.NOT. reg_marked(buf)) THEN
       CALL note_fail(name, 'stored references into the caller array before refusing')
    ELSE
       CALL note_pass(name)
    END IF
  END SUBROUTINE expect_refuse_reg

  SUBROUTINE expect_refuse_obj(name, error, buf)
    CHARACTER(LEN=*), INTENT(IN) :: name
    INTEGER, INTENT(IN) :: error
    TYPE(hobj_ref_t_f), INTENT(IN) :: buf(:)
    IF (error >= 0) THEN
       CALL note_fail(name, 'accepted a selection larger than the caller array')
    ELSE IF (.NOT. obj_marked(buf)) THEN
       CALL note_fail(name, 'stored references into the caller array before refusing')
    ELSE
       CALL note_pass(name)
    END IF
  END SUBROUTINE expect_refuse_obj

  SUBROUTINE expect_refuse_write(name, error)
    CHARACTER(LEN=*), INTENT(IN) :: name
    INTEGER, INTENT(IN) :: error
    IF (error >= 0) THEN
       CALL note_fail(name, 'wrote a selection larger than the caller array')
    ELSE
       CALL note_pass(name)
    END IF
  END SUBROUTINE expect_refuse_write

  ! Create VALUES (npoints integers) and REFS (region references, one per
  ! point of VALUES). written(i) refers to element i of VALUES.
  SUBROUTINE create_regref_file(filename, dims, npoints, written, ierr)
    CHARACTER(LEN=*), INTENT(IN) :: filename
    INTEGER(HSIZE_T), INTENT(IN) :: dims(:)
    INTEGER, INTENT(IN) :: npoints
    TYPE(hdset_reg_ref_t_f), ALLOCATABLE, INTENT(OUT) :: written(:)
    INTEGER, INTENT(OUT) :: ierr

    INTEGER(HID_T) :: file_id, val_space, ref_space, val_dset, ref_dset
    INTEGER(HSIZE_T) :: val_dims(1)
    INTEGER(HSIZE_T) :: start(1), count(1), ref_dim(1)
    INTEGER, ALLOCATABLE :: values(:)
    INTEGER :: i
    INTEGER :: rank

    ierr = -1
    rank = SIZE(dims)
    val_dims(1) = INT(npoints, HSIZE_T)
    ALLOCATE(written(npoints), values(npoints), STAT=ierr)
    IF (ierr /= 0) RETURN
    ierr = 0

    CALL h5fcreate_f(filename, H5F_ACC_TRUNC_F, file_id, ierr)
    IF (ierr /= 0) RETURN
    CALL h5screate_simple_f(1, val_dims, val_space, ierr)
    IF (ierr /= 0) RETURN
    CALL h5dcreate_f(file_id, 'VALUES', H5T_NATIVE_INTEGER, val_space, val_dset, ierr)
    IF (ierr /= 0) RETURN
    DO i = 1, npoints
       values(i) = i
    END DO
    CALL h5dwrite_f(val_dset, H5T_NATIVE_INTEGER, values, val_dims, ierr)
    IF (ierr /= 0) RETURN

    DO i = 1, npoints
       start(1) = INT(i - 1, HSIZE_T)
       count(1) = 1
       CALL h5sselect_hyperslab_f(val_space, H5S_SELECT_SET_F, start, count, ierr)
       IF (ierr /= 0) RETURN
       written(i)%ref = 0
       CALL h5rcreate_f(file_id, 'VALUES', val_space, written(i), ierr)
       IF (ierr /= 0) RETURN
    END DO

    CALL h5screate_simple_f(rank, dims, ref_space, ierr)
    IF (ierr /= 0) RETURN
    CALL h5dcreate_f(file_id, 'REFS', H5T_STD_REF_DSETREG, ref_space, ref_dset, ierr)
    IF (ierr /= 0) RETURN
    ref_dim(1) = INT(npoints, HSIZE_T)
    CALL h5dwrite_f(ref_dset, H5T_STD_REF_DSETREG, written, ref_dim, ierr)
    IF (ierr /= 0) RETURN

    CALL h5dclose_f(val_dset, ierr)
    CALL h5dclose_f(ref_dset, ierr)
    CALL h5sclose_f(val_space, ierr)
    CALL h5sclose_f(ref_space, ierr)
    CALL h5fclose_f(file_id, ierr)
  END SUBROUTINE create_regref_file

  SUBROUTINE create_objref_file(filename, dims, npoints, written, ierr)
    CHARACTER(LEN=*), INTENT(IN) :: filename
    INTEGER(HSIZE_T), INTENT(IN) :: dims(:)
    INTEGER, INTENT(IN) :: npoints
    TYPE(hobj_ref_t_f), ALLOCATABLE, INTENT(OUT) :: written(:)
    INTEGER, INTENT(OUT) :: ierr

    INTEGER(HID_T) :: file_id, grp, space, dset
    INTEGER(HSIZE_T) :: ref_dim(1)
    CHARACTER(LEN=32) :: name
    INTEGER :: i
    INTEGER :: rank

    ierr = -1
    rank = SIZE(dims)
    ALLOCATE(written(npoints), STAT=ierr)
    IF (ierr /= 0) RETURN
    ierr = 0

    CALL h5fcreate_f(filename, H5F_ACC_TRUNC_F, file_id, ierr)
    IF (ierr /= 0) RETURN
    DO i = 1, npoints
       WRITE (name, '("obj", I0)') i
       CALL h5gcreate_f(file_id, TRIM(name), grp, ierr)
       IF (ierr /= 0) RETURN
       CALL h5gclose_f(grp, ierr)
       IF (ierr /= 0) RETURN
       CALL h5rcreate_f(file_id, TRIM(name), written(i), ierr)
       IF (ierr /= 0) RETURN
    END DO

    CALL h5screate_simple_f(rank, dims, space, ierr)
    IF (ierr /= 0) RETURN
    CALL h5dcreate_f(file_id, 'REFS', H5T_STD_REF_OBJ, space, dset, ierr)
    IF (ierr /= 0) RETURN
    ref_dim(1) = INT(npoints, HSIZE_T)
    CALL h5dwrite_f(dset, H5T_STD_REF_OBJ, written, ref_dim, ierr)
    IF (ierr /= 0) RETURN

    CALL h5dclose_f(dset, ierr)
    CALL h5sclose_f(space, ierr)
    CALL h5fclose_f(file_id, ierr)
  END SUBROUTINE create_objref_file

  SUBROUTINE open_refs(filename, file_id, dset, ierr)
    CHARACTER(LEN=*), INTENT(IN) :: filename
    INTEGER(HID_T), INTENT(OUT) :: file_id, dset
    INTEGER, INTENT(OUT) :: ierr
    CALL h5fopen_f(filename, H5F_ACC_RDONLY_F, file_id, ierr)
    IF (ierr /= 0) RETURN
    CALL h5dopen_f(file_id, 'REFS', dset, ierr)
  END SUBROUTINE open_refs

  SUBROUTINE open_refs_write(filename, file_id, dset, ierr)
    CHARACTER(LEN=*), INTENT(IN) :: filename
    INTEGER(HID_T), INTENT(OUT) :: file_id, dset
    INTEGER, INTENT(OUT) :: ierr
    CALL h5fopen_f(filename, H5F_ACC_RDWR_F, file_id, ierr)
    IF (ierr /= 0) RETURN
    CALL h5dopen_f(file_id, 'REFS', dset, ierr)
  END SUBROUTINE open_refs_write

  SUBROUTINE close_ids(file_id, dset)
    INTEGER(HID_T), INTENT(IN) :: file_id, dset
    INTEGER :: error
    CALL h5dclose_f(dset, error)
    CALL h5fclose_f(file_id, error)
  END SUBROUTINE close_ids

  SUBROUTINE regref_read_match()
    CHARACTER(LEN=*), PARAMETER :: name = 'regref_read_match'
    INTEGER(HSIZE_T) :: dims(1)
    TYPE(hdset_reg_ref_t_f), ALLOCATABLE :: written(:)
    TYPE(hdset_reg_ref_t_f), ALLOCATABLE :: got(:)
    INTEGER(HSIZE_T) :: got_dim(1)
    INTEGER(HID_T) :: file_id, dset
    INTEGER :: error
    INTEGER :: i

    dims(1) = 2
    CALL create_regref_file('regref_read_match.h5', dims, 2, written, error)
    IF (error /= 0) THEN
       CALL note_fail(name, 'setup failed')
       RETURN
    END IF
    CALL open_refs('regref_read_match.h5', file_id, dset, error)
    IF (error /= 0) THEN
       CALL note_fail(name, 'open failed')
       RETURN
    END IF
    ALLOCATE(got(2))
    got_dim(1) = 2
    CALL h5dread_f(dset, H5T_STD_REF_DSETREG, got, got_dim, error)
    IF (error /= 0) THEN
       CALL note_fail(name, 'fitting read was refused')
    ELSE
       error = 0
       DO i = 1, 2
          IF (.NOT. reg_same(got(i), written(i))) error = 1
       END DO
       IF (error /= 0) THEN
          CALL note_fail(name, 'fitting read returned the wrong references')
       ELSE
          CALL note_pass(name)
       END IF
    END IF
    CALL close_ids(file_id, dset)
  END SUBROUTINE regref_read_match

  ! Dataset has 64 region references. The caller array holds 2. The
  ! selection is the last two points, not the dataset extent. A check of
  ! that selection followed by a read of the full dataset must not pass.
  SUBROUTINE regref_read_partial()
    CHARACTER(LEN=*), PARAMETER :: name = 'regref_read_partial'
    INTEGER(HSIZE_T) :: dims(1)
    TYPE(hdset_reg_ref_t_f), ALLOCATABLE :: written(:)
    TYPE(hdset_reg_ref_t_f), ALLOCATABLE :: got(:)
    INTEGER(HSIZE_T) :: got_dim(1)
    INTEGER(HSIZE_T) :: start(1), count(1), mem_dims(1)
    INTEGER(HID_T) :: file_id, dset, file_space, mem_space
    INTEGER :: error

    dims(1) = 64
    CALL create_regref_file('regref_read_partial.h5', dims, 64, written, error)
    IF (error /= 0) THEN
       CALL note_fail(name, 'setup failed')
       RETURN
    END IF
    CALL open_refs('regref_read_partial.h5', file_id, dset, error)
    IF (error /= 0) THEN
       CALL note_fail(name, 'open failed')
       RETURN
    END IF
    CALL h5dget_space_f(dset, file_space, error)
    IF (error /= 0) THEN
       CALL note_fail(name, 'dataspace failed')
       CALL close_ids(file_id, dset)
       RETURN
    END IF
    start(1) = 62
    count(1) = 2
    CALL h5sselect_hyperslab_f(file_space, H5S_SELECT_SET_F, start, count, error)
    mem_dims(1) = 2
    CALL h5screate_simple_f(1, mem_dims, mem_space, error)
    ALLOCATE(got(2))
    got_dim(1) = 2
    CALL h5dread_f(dset, H5T_STD_REF_DSETREG, got, got_dim, error, &
         mem_space_id=mem_space, file_space_id=file_space)
    IF (error /= 0) THEN
       CALL note_fail(name, 'selection that fits the caller array was refused')
    ELSE IF (.NOT. reg_same(got(1), written(63)) .OR. .NOT. reg_same(got(2), written(64))) THEN
       CALL note_fail(name, 'read did not return the selected references')
    ELSE
       CALL note_pass(name)
    END IF
    CALL h5sclose_f(mem_space, error)
    CALL h5sclose_f(file_space, error)
    CALL close_ids(file_id, dset)
  END SUBROUTINE regref_read_partial

  SUBROUTINE regref_read_default()
    CHARACTER(LEN=*), PARAMETER :: name = 'regref_read_default'
    INTEGER(HSIZE_T) :: dims(1)
    TYPE(hdset_reg_ref_t_f), ALLOCATABLE :: written(:)
    TYPE(hdset_reg_ref_t_f), ALLOCATABLE :: got(:)
    INTEGER(HSIZE_T) :: got_dim(1)
    INTEGER(HID_T) :: file_id, dset
    INTEGER :: error

    dims(1) = 64
    CALL create_regref_file('regref_read_default.h5', dims, 64, written, error)
    IF (error /= 0) THEN
       CALL note_fail(name, 'setup failed')
       RETURN
    END IF
    CALL open_refs('regref_read_default.h5', file_id, dset, error)
    IF (error /= 0) THEN
       CALL note_fail(name, 'open failed')
       RETURN
    END IF
    ALLOCATE(got(2))
    CALL mark_reg(got)
    got_dim(1) = 2
    CALL h5dread_f(dset, H5T_STD_REF_DSETREG, got, got_dim, error)
    CALL expect_refuse_reg(name, error, got)
    CALL close_ids(file_id, dset)
  END SUBROUTINE regref_read_default

  ! First dimension equals the caller length. The element count does not.
  SUBROUTINE regref_read_rank2()
    CHARACTER(LEN=*), PARAMETER :: name = 'regref_read_rank2'
    INTEGER(HSIZE_T) :: dims(2)
    TYPE(hdset_reg_ref_t_f), ALLOCATABLE :: written(:)
    TYPE(hdset_reg_ref_t_f), ALLOCATABLE :: got(:)
    INTEGER(HSIZE_T) :: got_dim(1)
    INTEGER(HID_T) :: file_id, dset
    INTEGER :: error

    dims(1) = 2
    dims(2) = 32
    CALL create_regref_file('regref_read_rank2.h5', dims, 64, written, error)
    IF (error /= 0) THEN
       CALL note_fail(name, 'setup failed')
       RETURN
    END IF
    CALL open_refs('regref_read_rank2.h5', file_id, dset, error)
    IF (error /= 0) THEN
       CALL note_fail(name, 'open failed')
       RETURN
    END IF
    ALLOCATE(got(2))
    CALL mark_reg(got)
    got_dim(1) = 2
    CALL h5dread_f(dset, H5T_STD_REF_DSETREG, got, got_dim, error)
    CALL expect_refuse_reg(name, error, got)
    CALL close_ids(file_id, dset)
  END SUBROUTINE regref_read_rank2

  SUBROUTINE regref_read_file_selection()
    CHARACTER(LEN=*), PARAMETER :: name = 'regref_read_file_selection'
    INTEGER(HSIZE_T) :: dims(1)
    TYPE(hdset_reg_ref_t_f), ALLOCATABLE :: written(:)
    TYPE(hdset_reg_ref_t_f), ALLOCATABLE :: got(:)
    INTEGER(HSIZE_T) :: got_dim(1)
    INTEGER(HSIZE_T) :: start(1), count(1)
    INTEGER(HID_T) :: file_id, dset, file_space
    INTEGER :: error

    dims(1) = 64
    CALL create_regref_file('regref_read_file_selection.h5', dims, 64, written, error)
    IF (error /= 0) THEN
       CALL note_fail(name, 'setup failed')
       RETURN
    END IF
    CALL open_refs('regref_read_file_selection.h5', file_id, dset, error)
    IF (error /= 0) THEN
       CALL note_fail(name, 'open failed')
       RETURN
    END IF
    CALL h5dget_space_f(dset, file_space, error)
    start(1) = 0
    count(1) = 32
    CALL h5sselect_hyperslab_f(file_space, H5S_SELECT_SET_F, start, count, error)
    ALLOCATE(got(2))
    CALL mark_reg(got)
    got_dim(1) = 2
    CALL h5dread_f(dset, H5T_STD_REF_DSETREG, got, got_dim, error, file_space_id=file_space)
    CALL expect_refuse_reg(name, error, got)
    CALL h5sclose_f(file_space, error)
    CALL close_ids(file_id, dset)
  END SUBROUTINE regref_read_file_selection

  SUBROUTINE regref_read_mem_selection()
    CHARACTER(LEN=*), PARAMETER :: name = 'regref_read_mem_selection'
    INTEGER(HSIZE_T) :: dims(1)
    TYPE(hdset_reg_ref_t_f), ALLOCATABLE :: written(:)
    TYPE(hdset_reg_ref_t_f), ALLOCATABLE :: got(:)
    INTEGER(HSIZE_T) :: got_dim(1)
    INTEGER(HSIZE_T) :: space_dims(1)
    INTEGER(HID_T) :: file_id, dset, space
    INTEGER :: error

    dims(1) = 64
    CALL create_regref_file('regref_read_mem_selection.h5', dims, 64, written, error)
    IF (error /= 0) THEN
       CALL note_fail(name, 'setup failed')
       RETURN
    END IF
    CALL open_refs('regref_read_mem_selection.h5', file_id, dset, error)
    IF (error /= 0) THEN
       CALL note_fail(name, 'open failed')
       RETURN
    END IF
    space_dims(1) = 64
    CALL h5screate_simple_f(1, space_dims, space, error)
    ALLOCATE(got(2))
    CALL mark_reg(got)
    got_dim(1) = 2
    CALL h5dread_f(dset, H5T_STD_REF_DSETREG, got, got_dim, error, &
         mem_space_id=space, file_space_id=space)
    CALL expect_refuse_reg(name, error, got)
    CALL h5sclose_f(space, error)
    CALL close_ids(file_id, dset)
  END SUBROUTINE regref_read_mem_selection

  SUBROUTINE regref_write_match()
    CHARACTER(LEN=*), PARAMETER :: name = 'regref_write_match'
    INTEGER(HSIZE_T) :: dims(1)
    TYPE(hdset_reg_ref_t_f), ALLOCATABLE :: written(:)
    TYPE(hdset_reg_ref_t_f), ALLOCATABLE :: got(:)
    INTEGER(HSIZE_T) :: ref_dim(1)
    INTEGER(HID_T) :: file_id, dset
    INTEGER :: error
    INTEGER :: i

    dims(1) = 2
    CALL create_regref_file('regref_write_match.h5', dims, 2, written, error)
    IF (error /= 0) THEN
       CALL note_fail(name, 'setup failed')
       RETURN
    END IF
    ! Overwrite with the same references through a buffer whose length
    ! matches the dataset.
    CALL open_refs_write('regref_write_match.h5', file_id, dset, error)
    ref_dim(1) = 2
    CALL h5dwrite_f(dset, H5T_STD_REF_DSETREG, written, ref_dim, error)
    CALL close_ids(file_id, dset)
    IF (error /= 0) THEN
       CALL note_fail(name, 'fitting write was refused')
       RETURN
    END IF
    CALL open_refs('regref_write_match.h5', file_id, dset, error)
    ALLOCATE(got(2))
    CALL h5dread_f(dset, H5T_STD_REF_DSETREG, got, ref_dim, error)
    IF (error /= 0) THEN
       CALL note_fail(name, 'read-back of fitting write failed')
    ELSE
       error = 0
       DO i = 1, 2
          IF (.NOT. reg_same(got(i), written(i))) error = 1
       END DO
       IF (error /= 0) THEN
          CALL note_fail(name, 'fitting write stored the wrong references')
       ELSE
          CALL note_pass(name)
       END IF
    END IF
    CALL close_ids(file_id, dset)
  END SUBROUTINE regref_write_match

  SUBROUTINE regref_write_partial()
    CHARACTER(LEN=*), PARAMETER :: name = 'regref_write_partial'
    INTEGER(HSIZE_T) :: dims(1)
    TYPE(hdset_reg_ref_t_f), ALLOCATABLE :: written(:)
    TYPE(hdset_reg_ref_t_f), ALLOCATABLE :: repl(:)
    TYPE(hdset_reg_ref_t_f), ALLOCATABLE :: got(:)
    INTEGER(HSIZE_T) :: ref_dim(1)
    INTEGER(HSIZE_T) :: start(1), count(1), mem_dims(1)
    INTEGER(HID_T) :: file_id, dset, file_space, mem_space
    INTEGER :: error

    dims(1) = 64
    CALL create_regref_file('regref_write_partial.h5', dims, 64, written, error)
    IF (error /= 0) THEN
       CALL note_fail(name, 'setup failed')
       RETURN
    END IF
    ! Two distinct references, different from the last two already stored.
    ALLOCATE(repl(2))
    repl(1) = written(1)
    repl(2) = written(2)
    CALL open_refs_write('regref_write_partial.h5', file_id, dset, error)
    CALL h5dget_space_f(dset, file_space, error)
    start(1) = 62
    count(1) = 2
    CALL h5sselect_hyperslab_f(file_space, H5S_SELECT_SET_F, start, count, error)
    mem_dims(1) = 2
    CALL h5screate_simple_f(1, mem_dims, mem_space, error)
    ref_dim(1) = 2
    CALL h5dwrite_f(dset, H5T_STD_REF_DSETREG, repl, ref_dim, error, &
         mem_space_id=mem_space, file_space_id=file_space)
    CALL h5sclose_f(mem_space, error)
    CALL h5sclose_f(file_space, error)
    CALL close_ids(file_id, dset)
    IF (error /= 0) THEN
       CALL note_fail(name, 'selection that fits the caller array was refused')
       RETURN
    END IF

    CALL open_refs('regref_write_partial.h5', file_id, dset, error)
    CALL h5dget_space_f(dset, file_space, error)
    start(1) = 62
    count(1) = 2
    CALL h5sselect_hyperslab_f(file_space, H5S_SELECT_SET_F, start, count, error)
    CALL h5screate_simple_f(1, mem_dims, mem_space, error)
    ALLOCATE(got(2))
    CALL h5dread_f(dset, H5T_STD_REF_DSETREG, got, ref_dim, error, &
         mem_space_id=mem_space, file_space_id=file_space)
    IF (error /= 0) THEN
       CALL note_fail(name, 'read-back of partial write failed')
    ELSE IF (.NOT. reg_same(got(1), repl(1)) .OR. .NOT. reg_same(got(2), repl(2))) THEN
       CALL note_fail(name, 'partial write did not store the selected references')
    ELSE
       CALL note_pass(name)
    END IF
    CALL h5sclose_f(mem_space, error)
    CALL h5sclose_f(file_space, error)
    CALL close_ids(file_id, dset)
  END SUBROUTINE regref_write_partial

  SUBROUTINE regref_write_default()
    CHARACTER(LEN=*), PARAMETER :: name = 'regref_write_default'
    INTEGER(HSIZE_T) :: dims(1)
    TYPE(hdset_reg_ref_t_f), ALLOCATABLE :: written(:)
    TYPE(hdset_reg_ref_t_f), ALLOCATABLE :: short(:)
    INTEGER(HSIZE_T) :: ref_dim(1)
    INTEGER(HID_T) :: file_id, dset
    INTEGER :: error

    dims(1) = 64
    CALL create_regref_file('regref_write_default.h5', dims, 64, written, error)
    IF (error /= 0) THEN
       CALL note_fail(name, 'setup failed')
       RETURN
    END IF
    ALLOCATE(short(2))
    short(1) = written(1)
    short(2) = written(2)
    CALL open_refs_write('regref_write_default.h5', file_id, dset, error)
    ref_dim(1) = 2
    CALL h5dwrite_f(dset, H5T_STD_REF_DSETREG, short, ref_dim, error)
    CALL expect_refuse_write(name, error)
    CALL close_ids(file_id, dset)
  END SUBROUTINE regref_write_default

  SUBROUTINE regref_write_file_selection()
    CHARACTER(LEN=*), PARAMETER :: name = 'regref_write_file_selection'
    INTEGER(HSIZE_T) :: dims(1)
    TYPE(hdset_reg_ref_t_f), ALLOCATABLE :: written(:)
    TYPE(hdset_reg_ref_t_f), ALLOCATABLE :: short(:)
    INTEGER(HSIZE_T) :: ref_dim(1)
    INTEGER(HSIZE_T) :: start(1), count(1)
    INTEGER(HID_T) :: file_id, dset, file_space
    INTEGER :: error

    dims(1) = 64
    CALL create_regref_file('regref_write_file_selection.h5', dims, 64, written, error)
    IF (error /= 0) THEN
       CALL note_fail(name, 'setup failed')
       RETURN
    END IF
    ALLOCATE(short(2))
    short(1) = written(1)
    short(2) = written(2)
    CALL open_refs_write('regref_write_file_selection.h5', file_id, dset, error)
    CALL h5dget_space_f(dset, file_space, error)
    start(1) = 0
    count(1) = 32
    CALL h5sselect_hyperslab_f(file_space, H5S_SELECT_SET_F, start, count, error)
    ref_dim(1) = 2
    CALL h5dwrite_f(dset, H5T_STD_REF_DSETREG, short, ref_dim, error, file_space_id=file_space)
    CALL expect_refuse_write(name, error)
    CALL h5sclose_f(file_space, error)
    CALL close_ids(file_id, dset)
  END SUBROUTINE regref_write_file_selection

  SUBROUTINE objref_read_match()
    CHARACTER(LEN=*), PARAMETER :: name = 'objref_read_match'
    INTEGER(HSIZE_T) :: dims(1)
    TYPE(hobj_ref_t_f), ALLOCATABLE :: written(:)
    TYPE(hobj_ref_t_f), ALLOCATABLE :: got(:)
    INTEGER(HSIZE_T) :: got_dim(1)
    INTEGER(HID_T) :: file_id, dset
    INTEGER :: error

    dims(1) = 2
    CALL create_objref_file('objref_read_match.h5', dims, 2, written, error)
    IF (error /= 0) THEN
       CALL note_fail(name, 'setup failed')
       RETURN
    END IF
    CALL open_refs('objref_read_match.h5', file_id, dset, error)
    ALLOCATE(got(2))
    got_dim(1) = 2
    CALL h5dread_f(dset, H5T_STD_REF_OBJ, got, got_dim, error)
    IF (error /= 0) THEN
       CALL note_fail(name, 'fitting read was refused')
    ELSE IF (got(1)%ref /= written(1)%ref .OR. got(2)%ref /= written(2)%ref) THEN
       CALL note_fail(name, 'fitting read returned the wrong references')
    ELSE
       CALL note_pass(name)
    END IF
    CALL close_ids(file_id, dset)
  END SUBROUTINE objref_read_match

  SUBROUTINE objref_read_default()
    CHARACTER(LEN=*), PARAMETER :: name = 'objref_read_default'
    INTEGER(HSIZE_T) :: dims(1)
    TYPE(hobj_ref_t_f), ALLOCATABLE :: written(:)
    TYPE(hobj_ref_t_f), ALLOCATABLE :: got(:)
    INTEGER(HSIZE_T) :: got_dim(1)
    INTEGER(HID_T) :: file_id, dset
    INTEGER :: error

    dims(1) = 64
    CALL create_objref_file('objref_read_default.h5', dims, 64, written, error)
    IF (error /= 0) THEN
       CALL note_fail(name, 'setup failed')
       RETURN
    END IF
    CALL open_refs('objref_read_default.h5', file_id, dset, error)
    ALLOCATE(got(2))
    CALL mark_obj(got)
    got_dim(1) = 2
    CALL h5dread_f(dset, H5T_STD_REF_OBJ, got, got_dim, error)
    CALL expect_refuse_obj(name, error, got)
    CALL close_ids(file_id, dset)
  END SUBROUTINE objref_read_default

  SUBROUTINE objref_read_rank2()
    CHARACTER(LEN=*), PARAMETER :: name = 'objref_read_rank2'
    INTEGER(HSIZE_T) :: dims(2)
    TYPE(hobj_ref_t_f), ALLOCATABLE :: written(:)
    TYPE(hobj_ref_t_f), ALLOCATABLE :: got(:)
    INTEGER(HSIZE_T) :: got_dim(1)
    INTEGER(HID_T) :: file_id, dset
    INTEGER :: error

    dims(1) = 2
    dims(2) = 32
    CALL create_objref_file('objref_read_rank2.h5', dims, 64, written, error)
    IF (error /= 0) THEN
       CALL note_fail(name, 'setup failed')
       RETURN
    END IF
    CALL open_refs('objref_read_rank2.h5', file_id, dset, error)
    ALLOCATE(got(2))
    CALL mark_obj(got)
    got_dim(1) = 2
    CALL h5dread_f(dset, H5T_STD_REF_OBJ, got, got_dim, error)
    CALL expect_refuse_obj(name, error, got)
    CALL close_ids(file_id, dset)
  END SUBROUTINE objref_read_rank2

  SUBROUTINE objref_write_match()
    CHARACTER(LEN=*), PARAMETER :: name = 'objref_write_match'
    INTEGER(HSIZE_T) :: dims(1)
    TYPE(hobj_ref_t_f), ALLOCATABLE :: written(:)
    TYPE(hobj_ref_t_f), ALLOCATABLE :: got(:)
    INTEGER(HSIZE_T) :: ref_dim(1)
    INTEGER(HID_T) :: file_id, dset
    INTEGER :: error

    dims(1) = 2
    CALL create_objref_file('objref_write_match.h5', dims, 2, written, error)
    IF (error /= 0) THEN
       CALL note_fail(name, 'setup failed')
       RETURN
    END IF
    CALL open_refs_write('objref_write_match.h5', file_id, dset, error)
    ref_dim(1) = 2
    CALL h5dwrite_f(dset, H5T_STD_REF_OBJ, written, ref_dim, error)
    CALL close_ids(file_id, dset)
    IF (error /= 0) THEN
       CALL note_fail(name, 'fitting write was refused')
       RETURN
    END IF
    CALL open_refs('objref_write_match.h5', file_id, dset, error)
    ALLOCATE(got(2))
    CALL h5dread_f(dset, H5T_STD_REF_OBJ, got, ref_dim, error)
    IF (error /= 0) THEN
       CALL note_fail(name, 'read-back of fitting write failed')
    ELSE IF (got(1)%ref /= written(1)%ref .OR. got(2)%ref /= written(2)%ref) THEN
       CALL note_fail(name, 'fitting write stored the wrong references')
    ELSE
       CALL note_pass(name)
    END IF
    CALL close_ids(file_id, dset)
  END SUBROUTINE objref_write_match

  SUBROUTINE objref_write_default()
    CHARACTER(LEN=*), PARAMETER :: name = 'objref_write_default'
    INTEGER(HSIZE_T) :: dims(1)
    TYPE(hobj_ref_t_f), ALLOCATABLE :: written(:)
    TYPE(hobj_ref_t_f), ALLOCATABLE :: short(:)
    INTEGER(HSIZE_T) :: ref_dim(1)
    INTEGER(HID_T) :: file_id, dset
    INTEGER :: error

    dims(1) = 64
    CALL create_objref_file('objref_write_default.h5', dims, 64, written, error)
    IF (error /= 0) THEN
       CALL note_fail(name, 'setup failed')
       RETURN
    END IF
    ALLOCATE(short(2))
    short(1) = written(1)
    short(2) = written(2)
    CALL open_refs_write('objref_write_default.h5', file_id, dset, error)
    ref_dim(1) = 2
    CALL h5dwrite_f(dset, H5T_STD_REF_OBJ, short, ref_dim, error)
    CALL expect_refuse_write(name, error)
    CALL close_ids(file_id, dset)
  END SUBROUTINE objref_write_default

  SUBROUTINE objref_write_file_selection()
    CHARACTER(LEN=*), PARAMETER :: name = 'objref_write_file_selection'
    INTEGER(HSIZE_T) :: dims(1)
    TYPE(hobj_ref_t_f), ALLOCATABLE :: written(:)
    TYPE(hobj_ref_t_f), ALLOCATABLE :: short(:)
    INTEGER(HSIZE_T) :: ref_dim(1)
    INTEGER(HSIZE_T) :: start(1), count(1)
    INTEGER(HID_T) :: file_id, dset, file_space
    INTEGER :: error

    dims(1) = 64
    CALL create_objref_file('objref_write_file_selection.h5', dims, 64, written, error)
    IF (error /= 0) THEN
       CALL note_fail(name, 'setup failed')
       RETURN
    END IF
    ALLOCATE(short(2))
    short(1) = written(1)
    short(2) = written(2)
    CALL open_refs_write('objref_write_file_selection.h5', file_id, dset, error)
    CALL h5dget_space_f(dset, file_space, error)
    start(1) = 0
    count(1) = 32
    CALL h5sselect_hyperslab_f(file_space, H5S_SELECT_SET_F, start, count, error)
    ref_dim(1) = 2
    CALL h5dwrite_f(dset, H5T_STD_REF_OBJ, short, ref_dim, error, file_space_id=file_space)
    CALL expect_refuse_write(name, error)
    CALL h5sclose_f(file_space, error)
    CALL close_ids(file_id, dset)
  END SUBROUTINE objref_write_file_selection

END PROGRAM tH5Dregref_count
