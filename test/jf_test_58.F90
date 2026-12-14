!*****************************************************************************************
!>
!  Module for the 58th unit test.
!  Tests for path handling (all three path modes) and the
!  error handling of the routines that use paths.

module jf_test_58_mod

    use json_module, wp => json_RK, IK => json_IK, LK => json_LK, CK => json_CK, RK => json_RK
    use, intrinsic :: iso_fortran_env , only: error_unit, output_unit

    implicit none

    private
    public :: test_58

    integer :: error_cnt = 0 !! error counter
    type(json_core) :: json  !! the core used in the tests

contains

    subroutine test_58(n_errors)

    !! 58th unit test.

    integer,intent(out) :: n_errors

    type(json_value),pointer :: p, c, child
    logical(LK) :: found, was_created, is_matrix, lval
    integer(IK) :: ival, max_str_len, var_type
    real(RK) :: rval
    integer(IK),dimension(:),allocatable :: ilen
    character(kind=CK,len=:),allocatable :: str, path, str_before
    character(kind=CK,len=32) :: buf
    character(kind=CK,len=10),dimension(:),allocatable :: cvec
    character(kind=CK,len=:),dimension(:),allocatable :: avec
    integer :: i

    !> invalid paths for `path_mode=1`
    character(len=*),dimension(*),parameter :: invalid_paths_1 = [ character(len=16) :: &
        'a]', &        ! unexpected ]
        'b(x)', &      ! invalid index
        'b(10)', &     ! index out of range
        'z(1)', &      ! array that doesn't exist
        'b(1)(1)' ]    ! not an array

    !> invalid paths for `path_mode=2`
    character(len=*),dimension(*),parameter :: invalid_paths_2 = [ character(len=16) :: &
        'a', &         ! must start with /
        '/', &         ! blank key
        '/a//b', &     ! blank key
        '/b/01', &     ! leading zero
        '/b/x', &      ! not an integer
        '/b/10', &     ! index out of range
        '/z' ]         ! key that doesn't exist

    !> invalid paths for `path_mode=3`
    character(len=*),dimension(*),parameter :: invalid_paths_3 = [ character(len=16) :: &
        'a', &         ! must start with $
        '$a', &        ! expecting [
        '$[', &        ! too short
        '$[]', &       ! blank
        '$[x]', &      ! not an integer
        '$[0]', &      ! not a valid index
        '$["b"][10]', & ! index out of range
        '$[""]', &     ! blank key
        '$["z"]', &    ! key that doesn't exist
        '$["a"', &     ! no end quote
        "$['a'", &     ! no end quote
        '$["a"]x' ]    ! expecting [

    character(kind=CK,len=*),parameter :: json_str = &
        CK_'{"a":1,"b":[1,2,3],"c":{"d":"x","e":[true,false]},"f":["a","bb",1]}'

    error_cnt = 0

    write(error_unit,'(A)') ''
    write(error_unit,'(A)') '================================='
    write(error_unit,'(A)') '   EXAMPLE 58'
    write(error_unit,'(A)') '================================='
    write(error_unit,'(A)') ''

    !-------------------------------------
    ! invalid paths
    !-------------------------------------

    write(error_unit,'(A)') 'invalid paths...'

    call json%initialize(path_mode=1_IK)
    call json%deserialize(p, json_str)
    do i = 1, size(invalid_paths_1)
        call check_invalid_path(p, trim(invalid_paths_1(i)))
    end do
    call json%destroy(p)

    call json%initialize(path_mode=2_IK)
    call json%deserialize(p, json_str)
    do i = 1, size(invalid_paths_2)
        call check_invalid_path(p, trim(invalid_paths_2(i)))
    end do
    call json%destroy(p)

    call json%initialize(path_mode=3_IK)
    call json%deserialize(p, json_str)
    do i = 1, size(invalid_paths_3)
        call check_invalid_path(p, trim(invalid_paths_3(i)))
    end do
    call json%destroy(p)

    !-------------------------------------
    ! valid paths
    !-------------------------------------

    write(error_unit,'(A)') 'valid paths...'

    ! starting from a child, use the root and this symbols:
    call json%initialize(path_mode=1_IK)
    call json%deserialize(p, json_str)
    call json%get(p, 'c', c)
    call json%get(c, '$.b(2)', ival, found)
    call check(found .and. ival==2_IK, 'path_mode=1: $ from child')
    call json%get(c, '@.d', str, found)
    call check(found .and. str==CK_'x', 'path_mode=1: @ from child')
    call json%destroy(p)

    call json%initialize(path_mode=2_IK)
    call json%deserialize(p, json_str)
    call json%get(p, '/b/0', ival, found)
    call check(found .and. ival==1_IK, 'path_mode=2: /b/0')
    call json%destroy(p)
    call json%initialize(path_mode=2_IK, trailing_spaces_significant=.false.)
    call json%deserialize(p, json_str)
    call json%get(p, '/c/d   ', str, found)
    call check(found .and. str==CK_'x', 'path_mode=2: trailing spaces')
    call json%destroy(p)

    call json%initialize(path_mode=3_IK)
    call json%deserialize(p, json_str)
    call json%get_child(p, CK_'c', c)
    call json%get(c, '$["b"][2]', ival, found)
    call check(found .and. ival==2_IK, 'path_mode=3: $ from child')
    call json%get(p, "$['c']['e'][1]", lval, found)
    call check(found .and. lval, 'path_mode=3: single quotes')
    call json%destroy(p)

    !-------------------------------------
    ! get_path
    !-------------------------------------

    write(error_unit,'(A)') 'get_path...'

    do i = 1, 3
        call json%initialize(path_mode=int(i,IK))
        call json%deserialize(p, json_str)
        call json%get_child(p, CK_'c', c)
        call json%get_child(c, CK_'e', child)
        call json%get_child(child, 2_IK, c)
        child => c
        call json%get_path(child, path, found)
        call check(found, 'get_path')
        write(error_unit,'(A,I1,A)') 'path_mode=',i,': '//path
        if (i==1) then
            call json%get_path(child, path, found, use_alt_array_tokens=.true., path_sep=CK_'/')
            call check(found, 'get_path with alt tokens')
            write(error_unit,'(A,I1,A)') 'path_mode=',i,': '//path
        end if
        call json%destroy(p)
    end do
    nullify(p)
    call json%get_path(p, path, found)
    call check(.not. found, 'get_path of unassociated pointer')

    !-------------------------------------
    ! create, rename, add, update by path
    !-------------------------------------

    write(error_unit,'(A)') 'create/rename/add/update...'

    ! can't create in path_mode=2:
    call json%initialize(path_mode=2_IK)
    call json%deserialize(p, json_str)
    call json%create(p, '/x', c)
    call check_exception('create in path_mode=2')
    call json%create(p, '/x', c, found=found)
    call check(.not. found, 'create in path_mode=2 [found]')
    call json%destroy(p)

    ! create in path_mode=3:
    call json%initialize(path_mode=3_IK)
    call json%deserialize(p, json_str)
    call json%create(p, '$["a"]["x"]', c, found, was_created) ! a is an integer, will be converted
    call check(found .and. was_created, 'create in path_mode=3 [integer to object]')
    call json%create(p, '$["c"]["d"][2]', c, found, was_created) ! d is a string, will be converted
    call check(found .and. was_created, 'create in path_mode=3 [string to array]')
    call json%create(p, '$["c"]', c, found, was_created)
    call check(found .and. .not. was_created, 'create in path_mode=3 [existing]')
    call json%create(p, '$[x]', c, found, was_created)
    call check(.not. found .and. .not. was_created, 'create in path_mode=3 [invalid]')
    call json%destroy(p)

    ! create in path_mode=1:
    call json%initialize(path_mode=1_IK)
    call json%deserialize(p, json_str)
    call json%create(p, 'g.h(2).i', c, found, was_created)
    call check(found .and. was_created, 'create in path_mode=1')
    call json%create(p, 'b(x)', c, found, was_created)
    call check(.not. found .and. .not. was_created, 'create in path_mode=1 [invalid]')
    call json%destroy(p)

    ! can't create a child of a scalar in path_mode=1:
    ! [nothing should be created, changed, or leaked]
    call json%deserialize(p, json_str)
    call json%print_to_string(p, str_before)
    call check_create_in_scalar('a.x')       ! leaf
    call check_create_in_scalar('a.x.y')     ! object member
    call check_create_in_scalar('a.x(1)')    ! named array
    call check_create_in_scalar('b(1)(3)')   ! array elements
    call check_create_in_scalar('b(1).x')    ! leaf in an array element
    call check_create_in_scalar('c.d(1)')    ! array elements in a string
    call json%destroy(p)

    call json%initialize()
    call json%deserialize(p, json_str)

    ! rename:
    call json%rename(p, 'c.d', CK_'dd', found)
    call check(found, 'rename')
    call json%rename(p, 'c.zzz', CK_'dd', found)
    call check(.not. found, 'rename [path not found]')
    call json%rename(p, 'c.zzz', CK_'dd')
    call check_exception('rename [path not found, no found argument]')

    ! add by path with a member:
    call json%create_integer(c, 1_IK, CK_'')
    call json%add_by_path(p, 'b(1)(1)', c, found, was_created)
    call check(.not. found, 'add_by_path [invalid path]')
    call json%destroy(c)
    call json%create_integer(c, 1_IK, CK_'')
    call json%add_by_path(p, 'b(1)(1)', c)
    call check_exception('add_by_path [invalid path, no found argument]')
    call json%destroy(c)
    nullify(c)
    call json%add_by_path(p, 'x', c, found, was_created)
    call check(.not. found .and. .not. was_created, 'add_by_path [unassociated pointer]')
    call json%add_by_path(p, 'x', c)
    call check_exception('add_by_path [unassociated pointer, no found argument]')

    ! add string vector by path with invalid ilen:
    call json%add_by_path(p, 'v1', [CK_'a  ',CK_'b  '], found, ilen=[1_IK])
    call check(.not. found, 'add_by_path [invalid ilen size]')
    call json%add_by_path(p, 'v2', [CK_'a  ',CK_'b  '], found, ilen=[1_IK,10_IK])
    call check(.not. found, 'add_by_path [invalid ilen element]')
    call json%add_by_path(p, 'v1', [CK_'a  ',CK_'b  '], ilen=[1_IK])
    call check_exception('add_by_path [invalid ilen size, no found argument]')
    call json%add_by_path(p, 'v2', [CK_'a  ',CK_'b  '], ilen=[1_IK,10_IK])
    call check_exception('add_by_path [invalid ilen element, no found argument]')

    ! update a non-scalar:
    call json%update(p, 'c', 1_IK, found)
    call check(.not. found, 'update an object with an integer')
    call json%update(p, 'c', .true., found)
    call check(.not. found, 'update an object with a logical')
    call json%update(p, 'c', 1.0_RK, found)
    call check(.not. found, 'update an object with a real')
    call json%update(p, 'c', CK_'x', found)
    call check(.not. found, 'update an object with a string')
    call json%clear_exceptions()

    ! info, matrix_info, string_info:
    call json%info(p, 'zzz', found, var_type)
    call check(.not. found, 'info [path not found]')
    call json%matrix_info(p, 'zzz', is_matrix, found)
    call check(.not. found, 'matrix_info [path not found]')
    call json%get(p, 'f', c)
    call json%string_info(c, ilen, max_str_len, found)
    call check(found .and. max_str_len==2_IK, 'string_info')
    call json%get(p, 'c', c)
    call json%string_info(c, ilen, max_str_len, found)
    call check(.not. found, 'string_info of an object')
    call json%destroy(p)

    call json%initialize(strict_type_checking=.true.)
    call json%deserialize(p, CK_'{"a":["a","bb",""],"b":["a",1]}')
    call json%get(p, 'a', c)
    call json%string_info(c, ilen, max_str_len, found)
    call check(found .and. max_str_len==2_IK, 'string_info [strict]')
    call json%get(p, 'b', c)
    call json%string_info(c, ilen, max_str_len, found)
    call check(.not. found, 'string_info [strict, not all strings]')

    ! conversion errors with strict type checking:
    call json%get(p, 'b(2)', str)
    call check_exception('get integer as string [strict, array element]')
    call json%get(p, 'b(2)', lval)
    call check_exception('get integer as logical [strict, array element]')
    call json%destroy(p)

    ! conversion errors with non-strict type checking:
    call json%initialize(strict_type_checking=.false.)
    call json%deserialize(p, CK_'{"a":[[1]],"b":{}}')
    call json%get(p, 'a(1)', lval)
    call check_exception('get array as logical [array element]')
    call json%get(p, 'b', lval)
    call check_exception('get object as logical')
    call json%get(p, 'a(1)', str)
    call check_exception('get array as string [array element]')
    call json%destroy(p)

    !-------------------------------------
    ! path routines with an unassociated pointer
    !-------------------------------------

    write(error_unit,'(A)') 'unassociated pointer...'

    do i = 1, 3
        call json%initialize(path_mode=int(i,IK))
        nullify(p)

        call json%get(p, 'a', c, found)
        call check(.not. found .and. .not. associated(c) .and. .not. json%failed(), &
                   'get with an unassociated pointer')
        call json%get(p, 'a', c)
        call check_exception('get with an unassociated pointer [no found argument]')
        call json%get(p, 'a', ival, found)
        call check(.not. found .and. .not. json%failed(), 'get integer with an unassociated pointer')
        call check(.not. json%valid_path(p, 'a'), 'valid_path with an unassociated pointer')
        call json%info(p, 'a', found, var_type)
        call check(.not. found .and. .not. json%failed(), 'info with an unassociated pointer')
        call json%rename(p, 'a', CK_'b', found)
        call check(.not. found .and. .not. json%failed(), 'rename with an unassociated pointer')

        if (i /= 2) then  ! create isn't supported for path_mode=2
            call json%create(p, 'a', c, found, was_created)
            call check(.not. found .and. .not. was_created .and. .not. associated(c) &
                       .and. .not. json%failed(), 'create with an unassociated pointer')
            call json%create(p, 'a', c)
            call check_exception('create with an unassociated pointer [no found argument]')
        end if
        call json%add_by_path(p, 'a', 1_IK, found, was_created)
        call check(.not. found .and. .not. was_created .and. .not. json%failed(), &
                   'add_by_path with an unassociated pointer')
        call json%add_by_path(p, 'a', 1_IK)
        call check_exception('add_by_path with an unassociated pointer [no found argument]')
        call json%create_integer(child, 1_IK, CK_'')
        call json%add_by_path(p, 'a', child, found, was_created)
        call check(.not. found .and. .not. was_created .and. .not. json%failed(), &
                   'add_by_path member with an unassociated pointer')
        call json%destroy(child)  ! it wasn't added
    end do
    call json%destroy()  ! reset to the default settings (e.g., path_mode=1)

    !-------------------------------------
    ! routines called when an exception is active
    !-------------------------------------

    write(error_unit,'(A)') 'exception active...'

    call json%initialize()
    call json%deserialize(p, json_str)
    call json%throw_exception(CK_'test exception')

    call json%get(p, 'a', c, found)
    call check(.not. found, 'get [exception active]')
    call json%get_child(p, 1_IK, c, found)
    call check(.not. found, 'get_child by index [exception active]')
    call json%get_child(p, CK_'a', c, found)
    call check(.not. found, 'get_child by name [exception active]')
    call json%create(p, 'x', c, found, was_created)
    call check(.not. found, 'create [exception active]')
    call json%rename(p, 'a', CK_'b', found)
    call check(.not. found, 'rename [exception active]')
    call json%create_integer(c, 1_IK, CK_'')
    call json%add_by_path(p, 'x', c, found, was_created)
    call check(.not. found, 'add_by_path [exception active]')
    call json%destroy(c)
    call json%add_by_path(p, 'x', [1_IK,2_IK], found, was_created)
    call check(.not. found, 'add_by_path integer vec [exception active]')
    call json%add_by_path(p, 'x', [.true.,.false.], found, was_created)
    call check(.not. found, 'add_by_path logical vec [exception active]')
    call json%add_by_path(p, 'x', [1.0_RK,2.0_RK], found, was_created)
    call check(.not. found, 'add_by_path real vec [exception active]')
    call json%add_by_path(p, 'x', [CK_'a',CK_'b'], found, was_created)
    call check(.not. found, 'add_by_path string vec [exception active]')
    call json%add_null_by_path(p, 'x', 2_IK, found, was_created)
    call check(.not. found, 'add_null_by_path vec [exception active]')
    call json%get(p, 'f', cvec, found)
    call check(.not. found, 'get string vec [exception active]')
    call json%get(p, 'f', avec, ilen, found)
    call check(.not. found, 'get alloc string vec [exception active]')
    call json%get(p, 'b', array_callback=callback, found=found)
    call check(.not. found, 'get array by path [exception active]')
    call json%clear_exceptions()

    ! get array by path, invalid path
    call json%get(p, 'zzz', array_callback=callback, found=found)
    call check(.not. found, 'get array by path [invalid path]')
    call json%get(p, 'zzz', array_callback=callback)
    call check_exception('get array by path [invalid path, no found argument]')

    ! get string vectors with elements that aren't strings:
    call json%initialize(strict_type_checking=.true.)
    call json%get(p, 'f', cvec, found)
    call check(.not. found, 'get string vec [not all strings]')
    call json%get(p, 'f', avec, ilen, found)
    call check(.not. found, 'get alloc string vec [not all strings]')
    call json%destroy(p)

    !-------------------------------------
    ! misc
    !-------------------------------------

    write(error_unit,'(A)') 'misc...'

    ! parse a long number:
    call json%initialize(strict_integer_type_checking=.false.)
    str = CK_'[0.'//repeat(CK_'1',600)//CK_']'
    call json%deserialize(p, str)
    call check(.not. json%failed(), 'parse a long number')
    call json%get(p, '(1)', rval)
    call check(abs(rval - 1.0_RK/9.0_RK) < 1.0e-6_RK, 'parse a long number [value]')
    call json%destroy(p)

    ! an integer that is too large, so it is returned as a real:
    call json%deserialize(p, CK_'[123456789012345678901234567890]')
    call check(.not. json%failed(), 'parse a large integer')
    call json%info(p, '(1)', found, var_type)
    call check(var_type == json_real, 'parse a large integer [real]')
    call json%destroy(p)

    ! the integer limits (huge is 2147483647 or 9223372036854775807,
    ! so the last digit is 7 for both 32 and 64-bit integers):
    write(buf,'(I0)') huge(1_IK)
    str = trim(buf)
    call check_integer(CK_'['//str//CK_']', huge(1_IK), 'largest integer')
    call check_integer(CK_'[-'//str(1:len(str)-1)//CK_'8]', -huge(1_IK)-1_IK, 'most negative integer')
    call check_real(CK_'['//str(1:len(str)-1)//CK_'8]', 'one more than the largest integer')
    call check_real(CK_'[-'//str(1:len(str)-1)//CK_'9]', 'one less than the most negative integer')

    ! string to integer conversions:
    call json%initialize(strict_type_checking=.false.)
    call json%deserialize(p, CK_'{"a":" 42 ","b":"-007","c":"1 2","d":"-","e":"4a"}')
    call json%get(p, 'a', ival)
    call check(.not. json%failed() .and. ival==42_IK, 'string to integer [blanks]')
    call json%get(p, 'b', ival)
    call check(.not. json%failed() .and. ival==-7_IK, 'string to integer [sign and leading zeros]')
    call json%get(p, 'c', ival)
    call check_exception('string to integer [embedded blank]')
    call json%get(p, 'd', ival)
    call check_exception('string to integer [sign only]')
    call json%get(p, 'e', ival)
    call check_exception('string to integer [not a digit]')
    call json%destroy(p)

    ! print an error message to the console:
    call json%throw_exception(CK_'test error message [console]')
    call json%print_error_message()
    call json%clear_exceptions()

    if (error_cnt == 0) then
        write(error_unit,'(A)') 'Success!'
    else
        write(error_unit,'(A)') 'Failed!'
    end if

    n_errors = error_cnt

    contains

        subroutine check_create_in_scalar(path)
        !! check that `create` and `add_by_path` fail for a path
        !! that has a scalar in it, and that `p` is not changed.
        character(len=*),intent(in) :: path
        type(json_value),pointer :: tmp, new
        character(kind=CK,len=:),allocatable :: str_after

        write(error_unit,'(A)') '  create in scalar: '//path

        call json%create(p, path, tmp, found, was_created)
        call check(.not. found .and. .not. was_created .and. .not. associated(tmp), &
                   'create in a scalar: '//path)
        call check(.not. json%failed(), 'create in a scalar [exception cleared]: '//path)

        call json%create(p, path, tmp)
        call check(json%failed() .and. .not. associated(tmp), &
                   'create in a scalar [no found argument]: '//path)
        call json%clear_exceptions()

        call json%create_integer(new, 1_IK, CK_'')
        call json%add_by_path(p, path, new, found, was_created)
        call check(.not. found .and. .not. was_created, 'add_by_path in a scalar: '//path)
        call json%destroy(new)  ! it wasn't added

        call json%print_to_string(p, str_after)
        call check(str_after == str_before, 'create in a scalar [unchanged]: '//path)

        end subroutine check_create_in_scalar

    end subroutine test_58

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
    call check(json%failed(), msg//': exception expected')
    call json%clear_exceptions()
    end subroutine check_exception

    subroutine check_invalid_path(p, path)
    !! check that a path is invalid, using various routines that take paths
    type(json_value),pointer :: p
    character(len=*),intent(in) :: path
    type(json_value),pointer :: tmp
    logical(LK) :: found
    integer(IK) :: ival
    write(error_unit,'(A)') '  invalid path: '//path
    call json%get(p, path, tmp, found)
    call check(.not. found, 'get with an invalid path: '//path)
    call json%get(p, path, tmp)
    call check_exception('get with an invalid path [no found argument]: '//path)
    call json%get(p, path, ival)
    call check_exception('get integer with an invalid path: '//path)
    call check(.not. json%valid_path(p, path), 'valid_path with an invalid path: '//path)
    end subroutine check_invalid_path

    subroutine check_integer(str, expected, msg)
    !! check that the first element of the array `str` is parsed as an integer
    character(kind=CK,len=*),intent(in) :: str
    integer(IK),intent(in) :: expected
    character(len=*),intent(in) :: msg
    type(json_value),pointer :: p
    integer(IK) :: ival, var_type
    logical(LK) :: found
    call json%deserialize(p, str)
    call json%info(p, '(1)', found, var_type)
    call json%get(p, '(1)', ival)
    call check(.not. json%failed() .and. var_type==json_integer .and. ival==expected, msg)
    call json%destroy(p)
    end subroutine check_integer

    subroutine check_real(str, msg)
    !! check that the first element of the array `str` is parsed as a real
    character(kind=CK,len=*),intent(in) :: str
    character(len=*),intent(in) :: msg
    type(json_value),pointer :: p
    integer(IK) :: var_type
    logical(LK) :: found
    call json%deserialize(p, str)
    call json%info(p, '(1)', found, var_type)
    call check(.not. json%failed() .and. var_type==json_real, msg)
    call json%destroy(p)
    end subroutine check_real

    subroutine callback(json, element, i, count)
    !! array callback function (doesn't do anything)
    class(json_core),intent(inout)      :: json
    type(json_value),pointer,intent(in) :: element
    integer(IK),intent(in)              :: i
    integer(IK),intent(in)              :: count
    end subroutine callback

end module jf_test_58_mod
!*****************************************************************************************

!*****************************************************************************************
#ifndef INTEGRATED_TESTS
program jf_test_58

    use jf_test_58_mod , only: test_58

    implicit none
    integer :: n_errors

    call test_58(n_errors)
    if (n_errors /= 0) stop 1

end program jf_test_58
#endif
!*****************************************************************************************
