!*****************************************************************************************
!>
!  Module for the 59th unit test.
!  Tests for `json_file` routines and the hash table.
!
!@note The `json_file(...)` constructors are not tested here,
!      since gfortran leaks memory when using them (see test 37).

module jf_test_59_mod

    use json_module, wp => json_RK, IK => json_IK, LK => json_LK, CK => json_CK, RK => json_RK
    use, intrinsic :: iso_fortran_env , only: error_unit, output_unit, real32

    implicit none

    private
    public :: test_59

contains

    subroutine test_59(error_cnt)

    !! 59th unit test.

    integer,intent(out) :: error_cnt

    type(json_core) :: json
    type(json_file) :: f, f2
    type(json_value),pointer :: p, p2
    logical(LK) :: found, is_matrix, status_ok
    integer(IK) :: ival, var_type, n_sets, set_size
    real(real32) :: r32
    real(real32),dimension(:),allocatable :: r32_vec
    character(kind=CK,len=:),allocatable :: str, name

    error_cnt = 0

    write(error_unit,'(A)') ''
    write(error_unit,'(A)') '================================='
    write(error_unit,'(A)') '   EXAMPLE 59'
    write(error_unit,'(A)') '================================='
    write(error_unit,'(A)') ''

    call json%initialize()

    !-------------------------------------
    ! misc json_file routines
    !-------------------------------------

    write(error_unit,'(A)') 'json_file routines...'

    ! matrix_info:
    call f%deserialize(CK_'{"m":[[1,2,3],[4,5,6]],"v":[1,2]}')
    call f%matrix_info('m', is_matrix, found, var_type, n_sets, set_size, name)
    call check(found .and. is_matrix .and. n_sets==2_IK .and. set_size==3_IK, 'matrix_info')
    call f%matrix_info(CK_'v', is_matrix, found)
    call check(found .and. .not. is_matrix, 'matrix_info [vector]')

    ! real32 with defaults:
    call f%get('zzz', r32, found, default=1.5_real32)
    call check(.not. found .and. r32==1.5_real32, 'get real32 with default')
    call f%get('v', r32_vec, found, default=[1.0_real32])
    call check(found .and. size(r32_vec)==2, 'get real32 vec with default')
    call f%get('zzz', r32_vec, found, default=[3.0_real32])
    call check(.not. found .and. r32_vec(1)==3.0_real32, 'get real32 vec with default [not found]')
    call f%destroy()

    ! load_from_string without destroying the pointer:
    call f%deserialize(CK_'{"a":1}', destroy_pointer=.false.)
    call f%get('a', ival, found)
    call check(found .and. ival==1_IK, 'deserialize with destroy_pointer=.false.')
    call f%destroy()

    ! load a file without destroying the pointer:
    call f%load('files/inputs/test1.json', destroy_pointer=.false.)
    call check(.not. f%failed(), 'load with destroy_pointer=.false.')
    call f%destroy()

    ! add a json_value, but don't destroy the original:
    call f%deserialize(CK_'{"a":1}')
    call f%get(p2)  ! the original
    call json%deserialize(p, CK_'{"b":2}')
    call f%add(p, destroy_original=.false.)
    call f%get('b', ival, found)
    call check(found .and. ival==2_IK, 'add with destroy_original=.false.')
    call json%destroy(p2)
    call f%destroy()

    ! add to an empty file (the root is created):
    call json%create_object(p, CK_'')
    call f%add('obj', p)
    call f%add('int', 1_IK)
    call f%add('log', .true.)
    call f%add_null('nulls', 2_IK)
    call f%add(CK_'str', 'x')
    call f%add('str2', CK_'y')
    call check(.not. f%failed(), 'add to an empty file')
    call f%destroy()
    call f%add('log', .true.)
    call check(.not. f%failed(), 'add logical to an empty file')
    call f%destroy()
    call f%add_null('nulls', 2_IK)
    call check(.not. f%failed(), 'add null vec to an empty file')
    call f%destroy()
    call f%add(CK_'str', 'x')
    call check(.not. f%failed(), 'add string to an empty file [1]')
    call f%destroy()
    call f%add('str', CK_'x')
    call check(.not. f%failed(), 'add string to an empty file [2]')
    call f%destroy()

    ! assign an empty file to a string:
    str = f
    call check(str == CK_'', 'assign an empty file to a string')

    ! move from a file with an exception:
    call f%deserialize(CK_'{"a":1}')
    call f%throw_exception(CK_'test exception')
    call f2%move(f)
    call check(f2%failed(), 'move from a file with an exception')
    call f%destroy()
    call f2%destroy()

    !-------------------------------------
    ! hash tables
    !-------------------------------------

    write(error_unit,'(A)') 'hash tables...'

    ! file with no data:
    call f%initialize_hash(status_ok)
    call check(.not. status_ok, 'initialize_hash with no data')
    call check(.not. f%is_hash_enabled(), 'is_hash_enabled with no data')
    call f%destroy()

    ! root is not an object:
    call f%deserialize(CK_'[1,2,3]')
    call f%initialize_hash(status_ok)
    call check(.not. status_ok, 'initialize_hash for an array')
    call f%destroy()

    ! trailing spaces are significant, and there are duplicate keys:
    call f%initialize(trailing_spaces_significant=.true., allow_duplicate_keys=.true.)
    call f%deserialize(CK_'{"a":1,"a ":2,"a":3}')
    call f%initialize_hash(status_ok)
    call check(status_ok, 'initialize_hash with trailing spaces significant')
    call check(f%is_hash_enabled(), 'is_hash_enabled')
    call f%get('a ', ival, found)
    call check(found .and. ival==2_IK, 'hash lookup with trailing space')
    call f%get('a', ival, found)
    call check(found .and. ival==3_IK, 'hash lookup with duplicate key [last one is used]')
    call f%destroy()

    if (error_cnt == 0) then
        write(error_unit,'(A)') 'Success!'
    else
        write(error_unit,'(A)') 'Failed!'
    end if

    contains

        subroutine check(ok, msg)
        logical(LK),intent(in) :: ok
        character(len=*),intent(in) :: msg
        if (.not. ok) then
            write(error_unit,'(A)') 'Error: '//msg
            error_cnt = error_cnt + 1
        end if
        end subroutine check

    end subroutine test_59

end module jf_test_59_mod
!*****************************************************************************************

!*****************************************************************************************
#ifndef INTEGRATED_TESTS
program jf_test_59

    use jf_test_59_mod , only: test_59

    implicit none
    integer :: n_errors

    call test_59(n_errors)
    if (n_errors /= 0) stop 1

end program jf_test_59
#endif
!*****************************************************************************************
