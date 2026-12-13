!*****************************************************************************************
!>
!  Module for the 57th unit test.
!  Tests for parser errors, `initialize` options, and file I/O errors.

module jf_test_57_mod

    use json_module, wp => json_RK, IK => json_IK, LK => json_LK, CK => json_CK, RK => json_RK
    use, intrinsic :: iso_fortran_env , only: error_unit, output_unit
    use, intrinsic :: ieee_arithmetic

    implicit none

    private
    public :: test_57

    character(len=*),parameter :: dir = 'files/' !! working directory

contains

    subroutine test_57(error_cnt)

    !! 57th unit test.

    integer,intent(out) :: error_cnt

    type(json_core) :: json
    type(json_value),pointer :: p
    integer(IK) :: i, iunit, istat, ival
    real(RK) :: rval
    logical(LK) :: found
    character(kind=CK,len=:),allocatable :: str
    character(len=*),parameter :: file = dir//'test57.json'

    !> invalid JSON strings that should fail to parse
    character(len=*),dimension(*),parameter :: invalid = [ character(len=32) :: &
        '{"a" 1}', &          ! missing colon
        '{1:2}', &            ! key is not a string
        '{"a":1', &           ! end of file in object
        '{"a":1,}', &         ! trailing comma in object
        '{"a":1 "b":2}', &    ! missing comma in object
        '{', &                ! end of file at start of object
        '{"a"', &             ! end of file after key
        '[1,2', &             ! end of file in array
        '[1,]', &             ! trailing comma in array
        '"abc', &             ! unterminated string
        '"a\qb"', &           ! invalid escape character
        '"a\u12"', &          ! too short hex sequence
        '"a\u12G4"', &        ! invalid hex character
        'tru', &              ! end of file in true
        'trxe', &             ! invalid true
        'nul', &              ! end of file in null
        'fals', &             ! end of file in false
        '1.2.3', &            ! invalid number
        '-', &                ! invalid number
        '@', &                ! unexpected character
        '{"a":', &            ! end of file before value
        '[', &                ! end of file at start of array
        '[1,', &              ! end of file after comma in array
        '{"a":1,', &          ! end of file after comma in object
        '[[[', &              ! end of file in nested arrays
        '{"a":[{"b":', &      ! end of file in nested objects and arrays
        '[[1.2.3]]', &        ! invalid number in nested array
        '{"a":{"b":tru}}', &  ! invalid true in nested object
        '[{"a\qb":1}]', &     ! invalid escape in nested key
        '[["a\qb"]]', &       ! invalid escape in nested string
        '{"a":[1,@]}', &      ! unexpected character in nested array
        ']', &                ! stray end of array
        '{"a":]}', &          ! end of array as an object value
        '[{"a":]}]', &        ! end of array as an object value in an array
        '[1 2]', &            ! space inside a number
        '[1'//achar(9)//'2]', &  ! tab inside a number
        '[1'//achar(10)//'2]', & ! newline inside a number
        '[1'//achar(13)//'2]', & ! carriage return inside a number
        '[1 .5]', &           ! space inside a real number
        '[- 1]', &            ! space after a minus sign
        '{"a":1 2}', &        ! space inside a number in an object
        '[1+2]', &            ! sign inside a number without an exponent
        '[1-2]', &            ! sign inside a number without an exponent
        '[1.5+2]', &          ! sign inside a real number without an exponent
        '{"a":1-2}', &        ! sign inside a number in an object
        '[1,2]]', &           ! extra characters at end
        '{"a":1}}' ]          ! extra characters at end

    error_cnt = 0

    write(error_unit,'(A)') ''
    write(error_unit,'(A)') '================================='
    write(error_unit,'(A)') '   EXAMPLE 57'
    write(error_unit,'(A)') '================================='
    write(error_unit,'(A)') ''

    !-------------------------------------
    ! parser errors
    !-------------------------------------

    write(error_unit,'(A)') 'parser errors...'

    do i = 1, size(invalid)
        call json%initialize(parser_mode=1_IK, allow_trailing_comma=.false.)
        call expect_parse_error(trim(invalid(i)), 'recursive parser')
        call json%initialize(parser_mode=2_IK, allow_trailing_comma=.false.)
        call expect_parse_error(trim(invalid(i)), 'non-recursive parser')
    end do

    ! maximum parse depth:
    call json%initialize(parser_mode=2_IK, &
                         parser_initial_stack_size=2_IK, &
                         parser_max_stack_size=4_IK)
    call expect_parse_error('[[[[[[[[1]]]]]]]]', 'maximum parse depth')
    call expect_parse_error('{"a":{"b":{"c":{"d":{"e":{}}}}}}', 'maximum parse depth')
    call expect_parse_error('[[[[[1]]]]]', 'maximum parse depth')  ! one more than the limit
    call json%deserialize(p, CK_'[[[[1]]]]')                      ! at the limit
    call check(.not. json%failed(), 'parse at the maximum depth')
    call json%destroy(p)

    ! stack growth:
    call json%initialize(parser_mode=2_IK, &
                         parser_initial_stack_size=1_IK, &
                         parser_max_stack_size=1000_IK)
    call json%deserialize(p, CK_'[[[[[[[[{"a":[[[1]]]}]]]]]]]]')
    call check(.not. json%failed(), 'stack growth')
    call json%destroy(p)

    ! invalid stack sizes:
    call json%initialize(parser_initial_stack_size=100_IK, &
                         parser_max_stack_size=10_IK)
    call check_exception('max stack size < initial stack size')
    call json%destroy()  ! reset to the defaults

    ! valid arrays and objects when trailing commas are not allowed:
    do i = 1, 2
        call json%initialize(parser_mode=i, allow_trailing_comma=.false.)
        call json%deserialize(p, CK_'{"a":[1,2],"b":[],"c":{},"d":[[1,2],[3]],"e":{"f":1,"g":2}}')
        call check(.not. json%failed(), 'valid JSON with allow_trailing_comma=.false.')
        if (json%failed()) call json%print_error_message(error_unit)
        call json%clear_exceptions()
        call json%destroy(p)
    end do

    ! numbers followed by whitespace:
    do i = 1, 2
        call json%initialize(parser_mode=i)
        call json%deserialize(p, CK_'[1 ,2'//achar(9,kind=CK)//',3'//achar(10,kind=CK)//&
                                 CK_',4'//achar(13,kind=CK)//achar(10,kind=CK)//CK_',-5.5e1 ]')
        call check_numbers('numbers followed by whitespace')
        call json%destroy(p)
    end do

    ! the same, in a file with CRLF line endings:
    open(newunit=iunit, file=file, status='REPLACE', access='STREAM', form='UNFORMATTED', iostat=istat)
    call check(istat==0, 'open test file [CRLF]')
    write(iunit) '[1'//achar(13)//achar(10)//&
                 ',2'//achar(9)//achar(13)//achar(10)//&
                 ',3 '//achar(13)//achar(10)//&
                 ',4'//achar(13)//achar(10)//&
                 ',-5.5e1'//achar(13)//achar(10)//&
                 ']'//achar(13)//achar(10)
    close(iunit)
    do i = 1, 2
        call json%initialize(parser_mode=i)
        call json%load(file, p)
        call check_numbers('numbers followed by whitespace [CRLF file]')
        call json%destroy(p)
    end do
    open(newunit=iunit, file=file, status='OLD', iostat=istat)
    close(iunit, status='DELETE', iostat=istat)

    ! trailing commas are OK if allowed:
    do i = 1, 2
        call json%initialize(parser_mode=i, allow_trailing_comma=.true.)
        call json%deserialize(p, CK_'{"a":[1,2,],"b":{"c":3,},}')
        call check(.not. json%failed(), 'allow_trailing_comma')
        call json%destroy(p)
    end do

    !-------------------------------------
    ! initialize options
    !-------------------------------------

    write(error_unit,'(A)') 'initialize options...'

    call json%initialize(path_mode=99_IK)
    call check_exception('invalid path_mode')
    call json%initialize(null_to_real_mode=99_IK)
    call check_exception('invalid null_to_real_mode')
    call json%initialize(null_to_integer_mode=99_IK)
    call check_exception('invalid null_to_integer_mode')
    call json%initialize(non_normal_mode=99_IK)
    call check_exception('invalid non_normal_mode')
    call json%initialize(parser_mode=99_IK)
    call check_exception('invalid parser_mode')
    call json%initialize(string_to_real_mode=99_IK)
    call check_exception('invalid string_to_real_mode')

    ! null_to_real_mode:
    call json%initialize(null_to_real_mode=1_IK)
    call json%deserialize(p, CK_'{"a":null,"b":[null]}')
    call json%get(p, 'a', rval)
    call check_exception('null_to_real_mode=1 [named]')
    call json%get(p, 'b(1)', rval)
    call check_exception('null_to_real_mode=1 [array element]')
    call json%destroy(p)
    call json%initialize(null_to_real_mode=3_IK)
    call json%deserialize(p, CK_'{"a":null}')
    call json%get(p, 'a', rval)
    call check(.not. json%failed() .and. rval == 0.0_RK, 'null_to_real_mode=3')
    call json%destroy(p)

    ! null_to_integer_mode:
    call json%initialize(null_to_integer_mode=1_IK)
    call json%deserialize(p, CK_'[null]')
    call json%get(p, '(1)', ival)
    call check_exception('null_to_integer_mode=1 [array element]')
    call json%destroy(p)

    ! non_normal_mode=2 : NaN and Infinity are printed as null
    call json%initialize(non_normal_mode=2_IK)
    call json%create_array(p, CK_'')
    call json%add(p, CK_'', ieee_value(rval, ieee_quiet_nan))
    call json%add(p, CK_'', ieee_value(rval, ieee_positive_inf))
    call json%add(p, CK_'', ieee_value(rval, ieee_negative_inf))
    call json%print_to_string(p, str)
    write(error_unit,'(A)') 'non_normal_mode=2: '//str
    call check(str == CK_'[null,null,null]' .or. index(str, CK_'NaN') == 0, 'non_normal_mode=2')
    call json%destroy(p)

    ! string_to_real_mode:
    do i = 1, 2
        call json%initialize(string_to_real_mode=i, strict_type_checking=.false.)
        call json%deserialize(p, CK_'{"a":1.5e0,"b":"2.5","c":"x"}')
        call json%get(p, 'a', rval)
        call check(.not. json%failed() .and. rval == 1.5_RK, 'string_to_real_mode [a]')
        call json%get(p, 'b', rval)
        call check(.not. json%failed() .and. rval == 2.5_RK, 'string_to_real_mode [b]')
        call json%get(p, 'c', rval)
        call check_exception('string_to_real_mode [c]')
        call json%clear_exceptions()
        call json%destroy(p)
        call json%deserialize(p, CK_'["x"]')
        call json%get(p, '(1)', rval)
        call check_exception('string_to_real_mode [array element]')
        call json%destroy(p)
    end do

    ! non-strict type checking conversions that fail:
    call json%initialize(strict_type_checking=.false.)
    call json%deserialize(p, CK_'{"a":"x","b":["x"],"c":[1],"d":{}}')
    call json%get(p, 'a', ival)
    call check_exception('string to integer [named]')
    call json%get(p, 'b(1)', ival)
    call check_exception('string to integer [array element]')
    call json%get(p, 'c', ival)
    call check_exception('array to integer [named]')
    call json%get(p, 'd', rval)
    call check_exception('object to real [named]')
    call json%get(p, 'c', str)
    call check_exception('array to string [named]')
    call json%get(p, 'b(1)', found)  ! a string that isn't "true" is false
    call check(.not. json%failed() .and. .not. found, 'string to logical [array element]')
    call json%destroy(p)
    call json%deserialize(p, CK_'[[1],{}]')
    call json%get(p, '(1)', ival)
    call check_exception('array to integer [array element]')
    call json%get(p, '(2)', rval)
    call check_exception('object to real [array element]')
    call json%get(p, '(2)', str)
    call check_exception('object to string [array element]')
    call json%destroy(p)

    ! strict type checking conversions that fail:
    call json%initialize(strict_type_checking=.true.)
    call json%deserialize(p, CK_'["x"]')
    call json%get(p, '(1)', ival)
    call check_exception('strict string to integer [array element]')
    call json%destroy(p)

    !-------------------------------------
    ! file errors
    !-------------------------------------

    write(error_unit,'(A)') 'file errors...'

    call json%initialize()

    ! file that doesn't exist:
    call json%load(dir//'this_file_does_not_exist.json', p)
    call check_exception('load a file that does not exist')

    ! unit of 0:
    call json%load(file, p, unit=0_IK)
    call check_exception('load with unit=0')

    ! write a test file:
    open(newunit=iunit, file=file, status='REPLACE', iostat=istat)
    call check(istat==0, 'open test file')
    write(iunit,'(A)') '{"a": 1, "b": 2, "a": 3}'
    close(iunit)

    ! load with a user-specified unit that is not open:
    iunit = 1001
    call json%initialize(allow_duplicate_keys=.true.)
    call json%load(file, p, unit=iunit)
    call check(.not. json%failed(), 'load with a unit that is not open')
    call json%destroy(p)

    ! load with a unit that is already open, and keep it open:
    ! [use the same open settings as the library]
#ifdef USE_UCS4
    open(newunit=iunit, file=file, status='OLD', action='READ', &
         form='FORMATTED', access='SEQUENTIAL', encoding='UTF-8', iostat=istat)
#else
    open(newunit=iunit, file=file, status='OLD', action='READ', &
         form='UNFORMATTED', access='STREAM', iostat=istat)
#endif
    call json%load(file, p, unit=iunit, close_unit_if_open=.false.)
    call check(.not. json%failed(), 'load with a unit that is already open')
    call json%destroy(p)
    close(iunit, iostat=istat)

    ! duplicate keys:
    call json%initialize(allow_duplicate_keys=.false.)
    call json%load(file, p)
    call check_exception('load a file with duplicate keys')
    call json%destroy(p)
    call json%initialize(allow_duplicate_keys=.true.)

    ! write to a unit that is opened for reading:
    call json%deserialize(p, CK_'{"a":1}')
    open(newunit=iunit, file=file, status='OLD', action='READ', iostat=istat)
    call json%print(p, iunit)
    call check_exception('print to a read-only unit')
    call json%throw_exception(CK_'test error message')
    call json%print_error_message(int(iunit))
    call json%clear_exceptions()
    close(iunit, status='DELETE', iostat=istat)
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
        call check(json%failed(), msg//': exception expected')
        call json%clear_exceptions()
        end subroutine check_exception

        subroutine check_numbers(msg)
        !! check that `p` is the array `[1,2,3,4,-55.0]`
        character(len=*),intent(in) :: msg
        integer(IK),dimension(:),allocatable :: ivec
        real(RK) :: r
        if (json%failed()) then
            call json%print_error_message(error_unit)
            call check(.false., msg//' [parse]')
            call json%clear_exceptions()
            return
        end if
        call check(json%count(p)==5_IK, msg//' [count]')
        call json%get(p, '(5)', r)
        call check(r==-55.0_RK, msg//' [real value]')
        call json%remove_if_present(p, '(5)')
        call json%get(p, ivec)
        call check(.not. json%failed(), msg//' [get integers]')
        call json%clear_exceptions()
        if (allocated(ivec)) then
            call check(all(ivec==[1_IK,2_IK,3_IK,4_IK]), msg//' [integer values]')
        end if
        end subroutine check_numbers

        subroutine expect_parse_error(s, msg)
        character(len=*),intent(in) :: s
        character(len=*),intent(in) :: msg
        type(json_value),pointer :: tmp
        character(kind=CK,len=:),allocatable :: error_msg
        logical(LK) :: status_ok
        call json%deserialize(tmp, s)
        call json%check_for_errors(status_ok, error_msg)
        if (status_ok) then
            write(error_unit,'(A)') 'Error: '//msg//' should have failed to parse: '//s
            error_cnt = error_cnt + 1
        else
            write(error_unit,'(A)') 'OK: '//s//' : '//error_msg
        end if
        call json%clear_exceptions()
        call json%destroy(tmp)
        end subroutine expect_parse_error

    end subroutine test_57

end module jf_test_57_mod
!*****************************************************************************************

!*****************************************************************************************
#ifndef INTEGRATED_TESTS
program jf_test_57

    use jf_test_57_mod , only: test_57

    implicit none
    integer :: n_errors

    call test_57(n_errors)
    if (n_errors /= 0) stop 1

end program jf_test_57
#endif
!*****************************************************************************************
