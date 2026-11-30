# interprocedural-slicer-miniscala
Project for program analysis

## Running tests

Open `build.sbt` in IntelliJ IDEA as a project and load it as an sbt project.
Let sbt finish downloading the dependencies. Tests use ScalaTest and live in
`src/tests/miniscala`. Run a test class or an individual `test(...)` using the
gutter run icon, or run all tests from the project root:

```shell
sbt test
```

To run only the IR test:

```shell
sbt "testOnly miniscala.IrTest"
```
