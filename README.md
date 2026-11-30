# Advent Of Code 2026

Clojure solutions for [Advent Of Code 2026](https://adventofcode.com/2026),
with shared input-parsing helpers. Generated using
[deps-new](https://github.com/seancorfield/deps-new).

## Requirements

- JDK 21 or newer; CI covers Java 21 and Java 25 (LTS).
- [Clojure CLI](https://clojure.org/guides/install_clojure) 1.12.7.1681 or newer.

The Clojure runtime and library versions are pinned in `deps.edn`. Dependencies
are downloaded automatically when running the commands below.

Z3 TurnKey is pinned to 4.14.1, the latest release confirmed by its
[upstream release page](https://github.com/tudo-aqua/z3-turnkey/releases).
Maven Central lists 5.3.3, but upstream does not currently list a matching
release or tag, so it is not selected automatically.

## Usage

Start a REPL for working on solutions:

```sh
clojure
```

Run the sample application:

```sh
clojure -M:run-m
clojure -M:run-m Someone
```

The `:run-x` alias invokes `com.App/greet` with a map of arguments; that function
returns a greeting string rather than printing it.

```sh
clojure -X:run-x :name '"Someone"'
```

## Tests and build

Tests live alongside the solutions under `src`, and puzzle inputs live under
`resources`. Both test commands discover tests without requiring namespaces
to end in `-test`.

```sh
clojure -M:test
clojure -T:build test
clojure -T:build ci
```

The `ci` task runs tests and builds
`target/AdventOfCode2026Clj-0.1.0-SNAPSHOT.jar`:

```sh
java -jar target/AdventOfCode2026Clj-0.1.0-SNAPSHOT.jar Someone
```

## Formatting

The project pins cljfmt in the `:fmt` alias, so local formatting and CI use the
same version without a global tool installation.

```sh
clojure -T:fmt check
clojure -T:fmt fix
```

## License

Distributed under the Eclipse Public License version 1.0.
