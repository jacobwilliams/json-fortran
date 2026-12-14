---
project: JSON-Fortran
summary: JSON-Fortran -- A Modern Fortran JSON API
author: Jacob Williams
src_dir: ./src
output_dir: ./doc
media_dir: ./media
favicon: ./media/json-fortran-32x32.png
project_github: https://github.com/jacobwilliams/json-fortran
project_download: https://github.com/jacobwilliams/json-fortran/releases/latest
github: https://github.com/jacobwilliams
website: http://degenerateconic.com
twitter: https://twitter.com/degenerateconic
preprocessor: gfortran -E
predocmark_alt: >
predocmark: <
docmark_alt:
docmark: !
display: public
         protected
         private
source: true
graph: true
sort: alpha
coloured_edges: true
extra_filetypes: .inc !
print_creation_date: true
creation_date: %Y-%m-%d %H:%M %z
extra_mods: iso_fortran_env:https://fortranwiki.org/fortran/show/iso_fortran_env
            ifcore:https://www.intel.com/content/www/us/en/docs/fortran-compiler/developer-guide-reference/2024-0/tracebackqq.html
            ieee_arithmetic:https://fortranwiki.org/fortran/show/ieee_arithmetic
md_extensions: markdown.extensions.toc
               markdown.extensions.smarty
---

--------------------

![json-fortran](media/json-fortran-logo-2.png)

**JSON-Fortran** is a user-friendly, thread-safe, and object-oriented
API for reading and writing [JSON](https://www.json.org) files, written
in modern Fortran.

[TOC]

Features
--------

* Read JSON from files or strings and write it to files, strings, or the console.
* Get and set values using simple path strings such as `'data.points(2).x'`.
* Supports all JSON types: objects, arrays, strings, numbers, logicals, and `null`.
* Scalar and vector getters and setters for `integer`, `real`, `logical`, and `character` data.
* Two levels of API: the high-level [[json_file]] class for everyday
  use, and the low-level [[json_core]]/[[json_value]] classes for full
  control over the JSON tree.
* No global state: each [[json_core]] instance has its own settings and
  error status, so the library is thread-safe.
* Errors are reported via status flags rather than stopping the program.
* Many options for parsing and printing (see [Settings](#settings)).
* Optional Unicode (UCS-4) support, and selectable real and integer kinds.
* Builds with fpm, CMake, and Visual Studio; also available from
  conda-forge and Homebrew.

Installation
------------

### Fortran Package Manager (fpm)

The easiest way to use JSON-Fortran in your own project is with
[fpm](https://fpm.fortran-lang.org). Add it to the dependencies in your
`fpm.toml`:

```toml
[dependencies]
json-fortran = { git = "https://github.com/jacobwilliams/json-fortran.git", tag = "{!.VERSION!}" }
```

To use different integer or real kinds (see [Kinds and Unicode](#kinds-and-unicode)),
add the corresponding features, for example `features = ["int64", "real128"]`.
Features require fpm 0.14 or later.

### CMake

```bash
mkdir build && cd build
cmake ..
make
make install
```

`make check` builds and runs the unit tests. Once installed, other CMake
projects can find the library with
`find_package(jsonfortran-${CMAKE_Fortran_COMPILER_ID})` and link to the
`jsonfortran::jsonfortran` (shared) or
`jsonfortran::jsonfortran-static` targets.

### Package managers

```bash
conda install --channel conda-forge json-fortran   # conda (macOS and Linux)
brew install json-fortran                          # Homebrew (macOS)
```

Other build options (Visual Studio, pixi) are described in the
[README](page/README.html).

### Compiler requirements

JSON-Fortran uses Fortran 2003/2008 features such as allocatable
character strings, type-bound procedures, and `newunit`. It is tested with
recent versions of GNU gfortran and Intel Fortran.

Quick start
-----------

Everything is available by using a single module:

```fortran
use json_module
```

### Reading a JSON file

Suppose the file `config.json` contains:

```json
{
  "name": "example",
  "version": 2,
  "data": {
    "tolerance": 1.0e-6,
    "values": [1.0, 2.0, 3.0],
    "enabled": true
  }
}
```

It can be read with the [[json_file]] class:

```fortran
program read_example

  use json_module, rk => json_rk, ik => json_ik

  implicit none

  type(json_file) :: json
  character(len=:), allocatable :: name
  integer(ik) :: version, max_iter
  real(rk) :: tol
  real(rk), dimension(:), allocatable :: values
  logical :: enabled, found

  call json%load(filename='config.json')
  if (json%failed()) then
    call json%print_error_message()
    error stop
  end if

  call json%get('name',             name,    found)
  call json%get('version',          version, found)
  call json%get('data.tolerance',   tol,     found)
  call json%get('data.values',      values,  found)
  call json%get('data.enabled',     enabled, found)
  if (.not. found) error stop 'data.enabled not found'

  ! a default can be supplied for a value that may be missing:
  call json%get('data.max_iter', max_iter, found, default=100_ik)

  write(*,*) name, version, tol, values, enabled, max_iter

  call json%destroy()

end program read_example
```

Each `get` returns `found=.false.` if the variable is not present (or has
the wrong type); in that case an exception is also set, which can be
checked with `json%failed()`. If `found` is present the exception is
cleared automatically, so it is safe to keep going.

JSON can also be read from a string:

```fortran
call json%deserialize('{"a": 1, "b": [true, false]}')
```

### Writing a JSON file

```fortran
program write_example

  use json_module, rk => json_rk

  implicit none

  type(json_file) :: json

  call json%initialize(compress_vectors=.true.)

  call json%add('name',          'example')
  call json%add('version',       2)
  call json%add('data.tolerance', 1.0e-6_rk)
  call json%add('data.values',   [1.0_rk, 2.0_rk, 3.0_rk])
  call json%add('data.enabled',  .true.)

  call json%print('output.json')   ! write to a file
  call json%print()                ! write to the console

  call json%destroy()

end program write_example
```

`add` creates any objects in the path that do not already exist. To
change a value that is already present, use `update` (which adds the
variable if it is not there):

```fortran
call json%update('version', 3, found)
```

To serialize to a string instead of a file:

```fortran
character(len=:), allocatable :: str
call json%serialize(str)
```

Path syntax
-----------

Values are located using a path string. By default (`path_mode=1`), the
syntax is a subset of JSONPath "dot-notation":

| Path                  | Refers to                                     |
|-----------------------|-----------------------------------------------|
| `name`                | the `name` member of the root object          |
| `data.tolerance`      | the `tolerance` member of the `data` object   |
| `data.values(2)`      | the second element of the `values` array      |
| `data.values[2]`      | same as above                                 |
| `$`                   | the root                                      |

**Array indices are 1-based**, as is usual in Fortran. Two other path
styles can be selected with `initialize`:

* `path_mode=2`: [RFC 6901](https://tools.ietf.org/html/rfc6901)
  "JSON Pointer" paths, such as `/data/values/1` (0-based).
* `path_mode=3`: JSONPath "bracket-notation", such as
  `$['data']['values'][2]`.

The separator used in the default mode can be changed with
`path_separator` (for example to `%`, if your keys contain a `.`).
See [[json_get_by_path_default]], [[json_get_by_path_rfc6901]], and
[[json_get_by_path_jsonpath_bracket]] for the details.

Working with the JSON tree
--------------------------

The [[json_file]] class is a convenient wrapper. For full control, use
the lower-level [[json_core]] class, which operates on pointers to
[[json_value]] nodes of the JSON tree. This is the best choice for
building complex structures, looping over arrays or object members, or
when the keys are not known in advance.

### Building a structure

```fortran
program build_example

  use json_module, rk => json_rk, ik => json_ik

  implicit none

  type(json_core) :: json
  type(json_value), pointer :: root, inp, arr, item
  integer(ik) :: i

  call json%initialize()

  call json%create_object(root, '')        ! the root object

  call json%create_object(inp, 'inputs')   ! a nested object
  call json%add(root, inp)
  call json%add(inp, 't0', 0.1_rk)
  call json%add(inp, 'tf', 1.1_rk)
  call json%add(inp, 'max_iter', 100_ik)

  call json%create_array(arr, 'points')    ! an array of objects
  call json%add(root, arr)
  do i = 1, 3
    call json%create_object(item, '')
    call json%add(item, 'x', real(i, rk))
    call json%add(item, 'y', real(i*i, rk))
    call json%add(arr, item)
  end do

  call json%print(root, 'build.json')

  call json%destroy(root)   ! free the memory
  if (json%failed()) call json%print_error_message()

end program build_example
```

Once a node is added to a parent with `add`, the parent owns it, so only
the root needs to be destroyed.

### Reading and looping over elements

```fortran
program loop_example

  use json_module, rk => json_rk, ik => json_ik

  implicit none

  type(json_core) :: json
  type(json_value), pointer :: root, arr, item
  real(rk) :: x
  integer(ik) :: i, n
  logical :: found

  call json%load(file='build.json', p=root)
  if (json%failed()) error stop 'error reading file'

  call json%get(root, 'points', arr, found)   ! pointer to the array
  if (found) then
    n = json%count(arr)                       ! number of elements
    do i = 1, n
      call json%get_child(arr, i, item)
      call json%get(item, 'x', x)
      write(*,*) i, x
    end do
  end if

  call json%destroy(root)

end program loop_example
```

Other useful [[json_core]] methods include `info` (type, number of
children, and name of a node), `get_child` by name, `get_next`,
`get_parent`, `remove`, `rename`, `clone`, and `traverse` (which calls a
user routine for every node in the tree).

### Checking the type of a value

Since `get` is a generic interface, the type of the value returned is
determined by the type of the variable passed to it. By default, a value
is converted to that type if possible (for example, an integer can be
retrieved as a real, or the string `"1"` as an integer); use
`strict_type_checking=.true.` to prevent this. To find out what type a
value actually is, use `info`, which returns one of the type parameters
`json_null`, `json_object`, `json_array`, `json_logical`, `json_integer`,
`json_real`, or `json_string`, along with the number of children (for an
object or array):

```fortran
integer(ik) :: var_type, n_children
logical :: found

call json%info('data.values', found, var_type, n_children)
if (found) then
  select case (var_type)
  case (json_array)
    write(*,*) 'an array with ', n_children, ' elements'
  case (json_object)
    write(*,*) 'an object with ', n_children, ' members'
  case (json_real, json_integer)
    write(*,*) 'a number'
  case default
    write(*,*) 'something else'
  end select
end if
```

This uses a [[json_file]]; for a [[json_core]], call
`json%info(p, var_type, n_children)` for a [[json_value]] pointer, or
`json%info(p, path, found, var_type, n_children)` for a path relative to it.

### Arrays of mixed types

The vector versions of `get` (e.g., for `real(rk), dimension(:)`) require
all the elements of the array to be of the same type. To read an array
whose elements are of different types, loop over the elements and check
the type of each one:

```fortran
program mixed_example

  use json_module, rk => json_rk, ik => json_ik

  implicit none

  type(json_core) :: json
  type(json_value), pointer :: root, item
  integer(ik) :: i, var_type, n_children, ival
  real(rk) :: rval
  logical :: lval
  character(len=:), allocatable :: cval

  call json%deserialize(root, '[1, 2.5, "three", true, null, [4, 5], {"six": 6}]')

  do i = 1, json%count(root)
    call json%get_child(root, i, item)
    call json%info(item, var_type, n_children)
    select case (var_type)
    case (json_integer)
      call json%get(item, ival)
      write(*,*) 'integer: ', ival
    case (json_real)
      call json%get(item, rval)
      write(*,*) 'real:    ', rval
    case (json_string)
      call json%get(item, cval)
      write(*,*) 'string:  ', cval
    case (json_logical)
      call json%get(item, lval)
      write(*,*) 'logical: ', lval
    case (json_null)
      write(*,*) 'null'
    case (json_array)
      write(*,*) 'array with ', n_children, ' elements'
    case (json_object)
      write(*,*) 'object with ', n_children, ' members'
    end select
  end do

  call json%destroy(root)

end program mixed_example
```

An array can be built the same way, by adding elements of different
types to it with `add` (see [Building a structure](#building-a-structure)).

### Moving between the two APIs

A [[json_file]] can be created from an existing tree, and the root of a
[[json_file]] can be retrieved as a [[json_value]] pointer:

```fortran
type(json_file) :: f
type(json_core) :: core
type(json_value), pointer :: p

f = json_file(root)    ! wrap an existing structure (f now owns it)

call f%get(p)          ! pointer to the root of the file
call f%get('a.b', p)   ! pointer to any value in the file
call f%get_core(core)  ! the json_core used by the file
```

### Reading and writing derived types

A [[json_value]] pointer can refer to any part of the tree, which makes
it easy to read and write nested derived types. A good pattern is to give
each type its own `from_json` and `to_json` methods, which read it from
(or write it to) a JSON object, and which call the methods of the
type's components for the nested objects. For example, for this file:

```json
{
  "line": {
    "name": "diagonal",
    "start": {"x": 0.0, "y": 0.0},
    "end":   {"x": 1.0, "y": 1.0}
  }
}
```

the types could be:

```fortran
module geometry

  use json_module, rk => json_rk

  implicit none

  private

  type, public :: point_t
    real(rk) :: x = 0.0_rk
    real(rk) :: y = 0.0_rk
  contains
    procedure :: from_json => point_from_json
    procedure :: to_json   => point_to_json
  end type point_t

  type, public :: line_t
    character(len=:), allocatable :: name
    type(point_t) :: start
    type(point_t) :: finish
  contains
    procedure :: from_json => line_from_json
    procedure :: to_json   => line_to_json
  end type line_t

contains

  subroutine point_from_json(me, json, p)
    !! read a point from the JSON object `p`
    class(point_t), intent(out) :: me
    type(json_core), intent(inout) :: json
    type(json_value), pointer, intent(in) :: p
    call json%get(p, 'x', me%x)
    call json%get(p, 'y', me%y)
  end subroutine point_from_json

  subroutine point_to_json(me, json, name, p)
    !! create a JSON object `p` for the point
    class(point_t), intent(in) :: me
    type(json_core), intent(inout) :: json
    character(len=*), intent(in) :: name
    type(json_value), pointer :: p
    call json%create_object(p, name)
    call json%add(p, 'x', me%x)
    call json%add(p, 'y', me%y)
  end subroutine point_to_json

  subroutine line_from_json(me, json, p)
    !! read a line from the JSON object `p`
    class(line_t), intent(out) :: me
    type(json_core), intent(inout) :: json
    type(json_value), pointer, intent(in) :: p
    type(json_value), pointer :: child
    call json%get(p, 'name', me%name)
    call json%get(p, 'start', child)      ! a pointer to the "start" object
    call me%start%from_json(json, child)  ! the point reads itself
    call json%get(p, 'end', child)
    call me%finish%from_json(json, child)
  end subroutine line_from_json

  subroutine line_to_json(me, json, name, p)
    !! create a JSON object `p` for the line
    class(line_t), intent(in) :: me
    type(json_core), intent(inout) :: json
    character(len=*), intent(in) :: name
    type(json_value), pointer :: p
    type(json_value), pointer :: child
    call json%create_object(p, name)
    call json%add(p, 'name', me%name)
    call me%start%to_json(json, 'start', child)  ! the point writes itself...
    call json%add(p, child)                      ! ...and is added to the line
    call me%finish%to_json(json, 'end', child)
    call json%add(p, child)
  end subroutine line_to_json

end module geometry
```

and they can be read and written like this:

```fortran
program derived_type_example

  use json_module
  use geometry

  implicit none

  type(json_file) :: f
  type(json_core) :: json
  type(json_value), pointer :: p, root
  type(line_t) :: line
  logical :: found

  ! read:
  call f%load(filename='line.json')
  call f%get('line', p, found)    ! pointer to the "line" object
  if (.not. found) error stop 'line not found'
  call f%get_core(json)           ! the json_core used by the file
  call line%from_json(json, p)
  if (json%failed()) error stop 'error reading the line'

  ! write:
  call json%create_object(root, '')
  call line%to_json(json, 'line', p)
  call json%add(root, p)
  call json%print(root, 'line_out.json')
  call json%destroy(root)

  call f%destroy()

end program derived_type_example
```

The same methods can be used for a component that is an array of
derived types, by looping over the elements of a JSON array (as in
[Reading and looping over elements](#reading-and-looping-over-elements)).

Error handling
--------------

JSON-Fortran does not stop the program when something goes wrong.
Instead, an exception flag is set inside the [[json_core]] (or
[[json_file]]) object, and subsequent operations are skipped until it is
cleared. Check for errors with:

```fortran
logical :: status_ok
character(len=:), allocatable :: error_msg

if (json%failed()) then
  call json%check_for_errors(status_ok, error_msg)
  write(*,*) 'Error: '//error_msg
  call json%clear_exceptions()
end if
```

or simply `call json%print_error_message()`. To stop immediately on any
error instead, use `call json%initialize(stop_on_error=.true.)`.

Settings
--------

Both [[json_core]] and [[json_file]] have an `initialize` method that
accepts optional arguments for controlling parsing and printing, for
example:

```fortran
call json%initialize(compact_reals=.true.,       &  ! print reals compactly
                     real_format='*',            &  ! list-directed real format
                     spaces_per_tab=4,           &  ! indentation
                     case_sensitive_keys=.false.,&
                     comment_char='#',           &  ! allow comments in JSON files
                     allow_trailing_comma=.true.,&
                     path_mode=2)                   ! use RFC 6901 paths
```

Some other useful settings are `no_whitespace` (minified output),
`compress_vectors` (print numeric arrays on one line),
`strict_type_checking` (do not convert between types when getting
values), `allow_duplicate_keys`, and `parser_mode=2` (a non-recursive
parser for very deeply nested files). See [[json_initialize]] for the
complete list.

Kinds and Unicode
-----------------

The library uses its own kind parameters, which are exported from
[[json_module]] as `json_RK` (reals), `json_IK` (integers), `json_LK`
(logicals), `json_CK` (strings), and `json_CDK` (default character kind).
The defaults are `real64` and `int32`. These can be changed when the
library is compiled, using the preprocessor flags `-DREAL32`, `-DREAL128`,
`-DINT8`, `-DINT16`, or `-DINT64`.

When JSON-Fortran is an fpm dependency, the same kinds can be selected with
the features `int16`, `int32`, `int64`, `real32`, `real64`, and
`real128`. Choose at most one integer and one real feature:

```toml
[dependencies]
json-fortran = { git = "https://github.com/jacobwilliams/json-fortran.git", tag = "{!.VERSION!}", features = ["int64"] }
```

To make sure the kind you need was selected, check it at compile
time, e.g., `storage_size(0_json_IK)`, since another package in the
build may also list JSON-Fortran with different features.

To compile the library with Unicode (UCS-4) string support, use
`-DUSE_UCS4` (gfortran only). In that case `json_CK` is the `ISO_10646`
character kind, and string arguments may be passed as either kind.

Thread safety
-------------

There is no global data in the library. Each [[json_core]] or
[[json_file]] instance holds its own settings and error state, so
separate instances can safely be used in separate threads.

More examples and documentation
-------------------------------

* The [unit tests](https://github.com/jacobwilliams/json-fortran/tree/master/test)
  are complete working programs that demonstrate nearly every feature
  of the library.
* The API documentation for the main classes: [[json_file]],
  [[json_core]], and [[json_value]].
* More examples can be found on the
  [wiki](https://github.com/jacobwilliams/json-fortran/wiki/Example-Usage).
* For more information about JSON, see <https://www.json.org>.

Releases
--------

The **current stable release** is **{!.VERSION!}** and can be [downloaded
on GitHub](https://github.com/jacobwilliams/json-fortran/releases/latest).
The documentation for the current version, **{!.VERSION!}**, can be
found [here](https://jacobwilliams.github.io/json-fortran/prev/{!.VERSION!}/index.html)[^1],
and a list of changes from the previous version are
[here](https://jacobwilliams.github.io/json-fortran/page/releases/index.html#change-log).

A list of all past releases, links to their documentation, and the
change log can be found on the
[releases page](https://jacobwilliams.github.io/json-fortran/page/releases/index.html).

License
-------

The JSON-Fortran source code and related files and documentation are
distributed under a permissive free software license (BSD-style).  See
the
[LICENSE](https://jacobwilliams.github.io/json-fortran/page/development-resources/LICENSE.html)
file for more details.

*[API]: Application Programming Interface: a set of routines, protocols, and tools for building software applications
*[JSON]: JavaScript Object Notation: A human friendly syntax for storing and exchanging data
*[current stable release]: {!.VERSION!}
*[latest stable release]: {!.VERSION!}

[^1]:
    Documentation for a particular release does not contain links
    back to *general* documentation; use the browser's back button to
    navigate back to <https://jacobwilliams.github.io/json-fortran/>
