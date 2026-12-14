title: pixi.toml

This is the [pixi](https://pixi.sh) configuration file. It defines the
environments with the compilers and tools used for development and
[continuous integration](CI.html), and the tasks used to build and
test JSON-Fortran, generate the coverage report, and generate the
documentation. Run `pixi task list` to list the tasks, and
`pixi run <task>` to run one.

```toml
{!pixi.toml!}
```
