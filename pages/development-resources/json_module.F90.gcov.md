title: Coverage Analysis

[TOC]

# Coverage analysis

[![Codecov](https://codecov.io/gh/jacobwilliams/json-fortran/branch/master/graph/badge.svg)](https://codecov.io/gh/jacobwilliams/json-fortran)

The test coverage of the library is measured by running the unit tests
with [gcov](https://gcc.gnu.org/onlinedocs/gcc/Gcov.html) and
[lcov](https://github.com/linux-test-project/lcov). The results of the
builds with and without Unicode (UCS4) support are merged, since some
procedures are only compiled with Unicode support. The results are
uploaded to [Codecov](https://codecov.io/gh/jacobwilliams/json-fortran),
and an HTML report is generated along with this documentation:

* [Line and function coverage report](|url|/coverage/index.html)

If all procedures are covered, then please take a look at the
[Codecov.io coverage info](https://codecov.io/gh/jacobwilliams/json-fortran/branch/master)
for the lines and branches that are not.

To generate the coverage report locally, run `pixi run coverage`
followed by `pixi run coverage-html` (the HTML report is written to
`build/coverage/html`). See [`pixi.toml`](pixi.html).
