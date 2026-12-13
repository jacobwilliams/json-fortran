!*****************************************************************************************
!>
!  Module for the 56th unit test.
!  Tests for `equals`, `validate`, and the error handling of
!  routines that are passed unassociated pointers.

module jf_test_56_mod

    use json_module, wp => json_RK, IK => json_IK, LK => json_LK, CK => json_CK, RK => json_RK
    use, intrinsic :: iso_fortran_env , only: error_unit, output_unit
    use, intrinsic :: ieee_arithmetic

    implicit none

    private
    public :: test_56

contains

    subroutine test_56(error_cnt)

    !! 56th unit test.

    integer,intent(out) :: error_cnt

    type(json_core) :: json
    type(json_value),pointer :: p1, p2, p, c, tmp
    logical(LK) :: is_valid
    character(kind=CK,len=:),allocatable :: error_msg
    real(RK) :: nan, inf
    integer(IK) :: n

    error_cnt = 0

    write(error_unit,'(A)') ''
    write(error_unit,'(A)') '================================='
    write(error_unit,'(A)') '   EXAMPLE 56'
    write(error_unit,'(A)') '================================='
    write(error_unit,'(A)') ''

    call json%initialize()

    nan = ieee_value(nan, ieee_quiet_nan)
    inf = ieee_value(inf, ieee_positive_inf)

    !-------------------------------------
    ! equals
    !-------------------------------------

    write(error_unit,'(A)') 'equals...'

    ! both null:
    nullify(p1, p2)
    call check(json%equals(p1, p2, verbose=.true.), 'two null pointers')

    ! one null:
    call json%create_integer(p1, 1_IK, CK_'a')
    call check(.not. json%equals(p1, p2, verbose=.true.), 'one null pointer')
    call check(.not. json%equals(p2, p1, verbose=.true.), 'one null pointer (reversed)')

    ! type mismatch:
    call json%create_string(p2, CK_'1', CK_'a')
    call check(.not. json%equals(p1, p2, verbose=.true.), 'type mismatch')
    call destroy_both()

    ! nulls:
    call json%create_null(p1, CK_'a')
    call json%create_null(p2, CK_'b')
    call check(json%equals(p1, p2, verbose=.true.), 'nulls')
    call destroy_both()

    ! logicals:
    call json%create_logical(p1, .true., CK_'a')
    call json%create_logical(p2, .false., CK_'a')
    call check(.not. json%equals(p1, p2, verbose=.true.), 'different logicals')
    call destroy_both()

    ! integers:
    call json%create_integer(p1, 1_IK, CK_'a')
    call json%create_integer(p2, 2_IK, CK_'a')
    call check(.not. json%equals(p1, p2, verbose=.true.), 'different integers')
    call destroy_both()

    ! reals:
    call compare_reals(1.0_RK, 2.0_RK, .false., 'different reals')
    call compare_reals(nan,    nan,    .true.,  'NaN and NaN')
    call compare_reals(nan,    1.0_RK, .false., 'NaN and finite')
    call compare_reals(1.0_RK, nan,    .false., 'finite and NaN')
    call compare_reals(inf,    inf,    .true.,  'Inf and Inf')
    call compare_reals(inf,    -inf,   .false., 'Inf and -Inf')
    call compare_reals(inf,    1.0_RK, .false., 'Inf and finite')
    call compare_reals(1.0_RK, -inf,   .false., 'finite and -Inf')

    ! strings:
    call json%create_string(p1, CK_'abc', CK_'a')
    call json%create_string(p2, CK_'abd', CK_'a')
    call check(.not. json%equals(p1, p2, verbose=.true.), 'different strings')
    call destroy_both()

    ! arrays:
    call json%deserialize(p1, CK_'[1,2,3]')
    call json%deserialize(p2, CK_'[1,2]')
    call check(.not. json%equals(p1, p2, verbose=.true.), 'arrays of different sizes')
    call destroy_both()
    call json%deserialize(p1, CK_'[1,2,3]')
    call json%deserialize(p2, CK_'[1,2,4]')
    call check(.not. json%equals(p1, p2, verbose=.true.), 'arrays with different elements')
    call destroy_both()

    ! objects:
    call json%deserialize(p1, CK_'{"a":1,"b":2}')
    call json%deserialize(p2, CK_'{"a":1}')
    call check(.not. json%equals(p1, p2, verbose=.true.), 'objects of different sizes')
    call destroy_both()
    call json%deserialize(p1, CK_'{"a":1,"b":2}')
    call json%deserialize(p2, CK_'{"a":1,"c":2}')
    call check(.not. json%equals(p1, p2, verbose=.true.), 'objects with different keys')
    call destroy_both()
    call json%deserialize(p1, CK_'{"a":1,"b":{"c":[1,2,{"d":true}]}}')
    call json%deserialize(p2, CK_'{"a":1,"b":{"c":[1,2,{"d":false}]}}')
    call check(.not. json%equals(p1, p2, verbose=.true.), 'objects with different nested values')
    call destroy_both()
    call json%deserialize(p1, CK_'{"b":{"c":[1,2,{"d":null}]},"a":"x"}')
    call json%deserialize(p2, CK_'{"a":"x","b":{"c":[1,2,{"d":null}]}}')
    call check(json%equals(p1, p2), 'objects with keys in different order')
    call destroy_both()

    ! an uninitialized json_value (unknown variable type)
    allocate(p1, p2)
    call check(.not. json%equals(p1, p2, verbose=.true.), 'unknown variable types')
    deallocate(p1, p2)

    !-------------------------------------
    ! validate
    !-------------------------------------

    write(error_unit,'(A)') 'validate...'

    nullify(p)
    call json%validate(p, is_valid, error_msg)
    call check(.not. is_valid, 'validate unassociated pointer')

    ! an uninitialized json_value (unknown variable type)
    allocate(p)
    call json%validate(p, is_valid, error_msg)
    call check(.not. is_valid, 'validate unknown variable type')
    deallocate(p)

    ! a child can't be added to a non-array/object
    call json%create_integer(p, 1_IK, CK_'a')
    call json%create_integer(c, 2_IK, CK_'b')
    call json%add(p, c)
    call check(json%failed(), 'add child to an integer')
    call json%clear_exceptions()
    call json%destroy(p)
    call json%destroy(c)

    ! an object member without a name
    call json%deserialize(p, CK_'{"arr":[1,2]}')  ! array elements have no name
    call json%create_integer(tmp, 1_IK, CK_'')
    call json%add(p, tmp)        ! this one has a blank name, which is OK
    call json%validate(p, is_valid, error_msg)
    call check(is_valid, 'validate object with array element and blank name')
    call json%destroy(p)

    ! validate with an exception active
    call json%initialize(allow_duplicate_keys=.false.)
    call json%deserialize(p, CK_'{"a":1,"b":2}')
    call json%throw_exception(CK_'an exception')
    call json%validate(p, is_valid, error_msg)
    call check(is_valid, 'validate with an exception active')
    call check(json%failed(), 'validate preserves an existing exception')
    call json%clear_exceptions()
    call json%destroy(p)
    call json%initialize()

    !-------------------------------------
    ! routines with unassociated pointers
    !-------------------------------------

    write(error_unit,'(A)') 'unassociated pointers...'

    nullify(p, c)

    n = json%count(p)
    call check_exception('count')
    call json%get_parent(p, c)
    call check_exception('get_parent')
    call json%get_next(p, c)
    call check_exception('get_next')
    call json%get_previous(p, c)
    call check_exception('get_previous')
    call json%get_tail(p, c)
    call check_exception('get_tail')
    call json%get_child(p, c)
    call check_exception('get_child')
    call json%create_integer(c, 1_IK, CK_'a')
    call json%add(p, c)
    call check_exception('add')
    call json%swap(c, c)
    call check(json%failed(), 'swap an element with itself')
    call json%clear_exceptions()
    call json%destroy(c)

    !-------------------------------------
    ! misc.
    !-------------------------------------

    write(error_unit,'(A)') 'misc...'

    ! swap the last two elements in an array
    call json%deserialize(p, CK_'[1,2,3]')
    call json%get_child(p, 2_IK, p1)
    call json%get_child(p, 3_IK, p2)
    call json%swap(p2, p1)
    call json%get_child(p, 3_IK, c)
    call json%get(c, n)
    call check(n == 2_IK, 'swap last two elements')
    call json%validate(p, is_valid, error_msg)
    call check(is_valid, 'swap last two elements: validate')
    call json%destroy(p)

    ! remove the only child of an object
    call json%deserialize(p, CK_'{"a":1}')
    call json%get_child(p, 1_IK, c)
    call json%remove(c)
    call check(json%count(p) == 0_IK, 'remove only child')
    call json%validate(p, is_valid, error_msg)
    call check(is_valid, 'remove only child: validate')
    call json%destroy(p)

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

        subroutine check_exception(msg)
        !! check that an exception was thrown, and then clear it.
        character(len=*),intent(in) :: msg
        call check(json%failed(), msg//' with unassociated pointer')
        call json%clear_exceptions()
        end subroutine check_exception

        subroutine destroy_both()
        call json%destroy(p1)
        call json%destroy(p2)
        end subroutine destroy_both

        subroutine compare_reals(r1, r2, expected, msg)
        real(RK),intent(in) :: r1, r2
        logical(LK),intent(in) :: expected
        character(len=*),intent(in) :: msg
        call json%create_real(p1, r1, CK_'a')
        call json%create_real(p2, r2, CK_'a')
        call check(json%equals(p1, p2, verbose=.true.) .eqv. expected, msg)
        call destroy_both()
        end subroutine compare_reals

    end subroutine test_56

end module jf_test_56_mod
!*****************************************************************************************

!*****************************************************************************************
#ifndef INTEGRATED_TESTS
program jf_test_56

    use jf_test_56_mod , only: test_56

    implicit none
    integer :: n_errors

    call test_56(n_errors)
    if (n_errors /= 0) stop 1

end program jf_test_56
#endif
!*****************************************************************************************
