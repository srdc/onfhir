# Migrating from Repofyr 4.x to 5.0.0

This guide is for deployments running a Repofyr 4.x server and for projects
that build on the `io.repofyr:repofyr-*` artifacts. Coming from the onFHIR 3.x
server, follow [onFHIR 3.x to Repofyr 4.0.0](onfhir-3.x-to-repofyr-4.0.md)
first; that guide covers the coordinate and package renames, which 5.0.0 does
not repeat.

## 1. Overview

5.0.0 moves the server to Java 21 and to the `io.onfhir` reusable libraries
5.0.0, and brings its other dependencies up to date. No configuration key, no
stored-data convention, no REST behavior and no `io.repofyr` class or method
was changed on purpose. It is a major release because three things a running
deployment depends on moved:

| | 4.x | 5.0.x |
|---|---|---|
| Java | 11 or newer | **21 or newer** |
| MongoDB server | 3.6 or newer | **4.2 or newer** |
| Kafka brokers (if `kafka.enabled`) | 0.10 or newer | **2.1 or newer** |
| `io.onfhir` libraries | 4.0.0 | **5.0.0** |
| json4s | 3.7.0-M11 | **4.0.7** |
| Jackson | 2.12.2 | 2.21.9 |
| Scala | 2.13.16 | 2.13.18 |
| Akka / Akka HTTP | 2.8.5 / 10.5.3 | 2.8.5 / 10.5.3 (5.0.0 shipped 2.8.8) |
| MongoDB driver | 5.1.3 | 5.16.0 |
| Kafka | `kafka_2.13` 3.6.1 | `kafka-clients` 4.4.0 |

Upgrade to 5.0.1 or later, not to 5.0.0. 5.0.0 shipped Akka 2.8.8, which
terminates the server 15 minutes after it starts unless an Akka license key
is configured. 5.0.1 returns to Akka 2.8.5 and is otherwise the same release;
see the [changelog](../../CHANGELOG.md).

Which sections apply to you:

- You run the published container images: sections 2 and 3.
- You run `repofyr-server-standalone.jar` on your own JVM: sections 2 and 3.
- You depend on `repofyr-server-*` or `repofyr-core` from your own project,
  for example to add custom operations: all sections.

## 2. What did not change

- Runtime configuration: every key under `server`, `fhir`, `akka`, `kafka` and
  `mongodb`, and every environment variable the container entrypoint reads.
- Stored data. A 4.x database is opened by 5.0.0 as it is; there is no data
  migration, and a rollback to 4.x needs none either.
- Kafka topic names, the `onfhir` client id and the JSON event payload.
- Maven coordinates, Scala packages, logger names and the operation dispatch
  table.
- The FHIR REST API, with the FHIRPath exception in section 3.4.

## 3. Deployment changes

### 3.1 Java 21

The artifacts are Java 21 bytecode and the `io.onfhir` libraries they load are
too. On an older JVM the server does not start; it fails with
`UnsupportedClassVersionError`.

- **Container images:** nothing to do. The images are built on
  `eclipse-temurin:21-jre`.
- **Standalone jar:** install a Java 21 runtime and start the server as before.
  `JAVA_OPTIONS` and `-D` overrides are unchanged.

### 3.2 MongoDB 4.2 or newer

The MongoDB driver moved from 5.1.3 to 5.16.0, which refuses to connect to
servers older than 4.2. If your MongoDB is 3.6 or 4.0, upgrade it before you
upgrade Repofyr. The sample `docker-compose.yml` uses `mongo:7.0`, as before.

### 3.3 Kafka brokers 2.1 or newer

This applies only when `kafka.enabled` is `true`. Repofyr now ships the Kafka
4.4.0 client, and Kafka 4.x clients do not talk to brokers older than 2.1.
Topic names, the client id and the messages are unchanged, so consumers of the
`fhir` and `onfhir.subscription` topics need no change.

### 3.4 FHIRPath on integral numbers

5.0.0 picks up a library fix that 4.1.0 did not include. Two things follow:

- Integral values above 2^53 are exact. They used to be read through a
  `Double`, so neighbouring `integer64` values could compare equal.
- A number written without a fractional part reports zero decimal places
  instead of one. `2.lowBoundary()` answers `1.5` rather than `1.95`, and the
  quantity literal `1 'U'` no longer renders as `1.0 'U'`. Numbers written with
  a decimal point behave as before.

Re-check custom search parameter expressions and profile invariants that use
`~`, `toString()`, `lowBoundary()` or `highBoundary()` on whole numbers.

### 3.5 Logback

Logback moved from 1.6.3 to 1.6.8 within the same line. A deployment that
supplies its own `logback.xml` needs no change.

## 4. Projects that build on Repofyr

### 4.1 Build on JDK 21 and recompile

Set your compiler target to 21, and recompile against 5.0.0. Do not drop the
5.0.0 jars in place of 4.x ones: json4s 4.0 turned `JValue`, `JObject`,
`JArray` and the other AST types from classes nested in `org.json4s.JsonAST`
into top-level classes in `org.json4s`. `io.onfhir.api.Resource` is an alias
for one of them, so almost every Repofyr and library method that takes or
returns FHIR content has a new binary signature. Code compiled against 4.x
fails at run time with `NoSuchMethodError` or
`NoClassDefFoundError: org/json4s/JsonAST$JValue`.

Your sources most likely need no edit. json4s keeps source aliases, so imports
such as `org.json4s.JsonAST.JObject` still compile; Repofyr's own sources did
not change for this.

The class name an `OperationDefinition` gives for its handler is a string, so
nothing checks it at build time. After recompiling, call each custom operation
once: a handler jar that was left at its 4.x build fails only when invoked.

### 4.2 Align json4s, Jackson and Scala

- Every json4s module on your classpath must be 4.0.x, including ones you
  declare yourself such as `json4s-ext` or `json4s-xml`.
- Do not move to json4s 4.1 or later. It is published under a different group,
  `io.github.json4s`, so it would sit beside the 4.0.7 that Repofyr and the
  libraries use instead of replacing it.
- Jackson resolves to 2.21.9 through the Repofyr artifacts. If another
  dependency of yours selects a different version, check with
  `mvn dependency:tree -Dincludes=com.fasterxml.jackson.core` and manage it.
- Use Scala 2.13.18 or a later 2.13 release, and declare `scala-library`
  yourself.

The [library migration guide](https://github.com/srdc/onfhir-libs/blob/v5.0.0/docs/migration/4.x-to-5.0.0.md)
has the details, including the Nimbus 10 and ANTLR 4.13 notes for code that
uses those directly.

### 4.3 Dependencies that no longer arrive through Repofyr

| No longer transitive | Why | If you used it |
|---|---|---|
| `org.json4s:json4s-xml_2.13` | Repofyr never used it; `onfhir-common` stopped declaring it | declare it, at 4.0.7 |
| `org.apache.kafka:kafka_2.13` and what it brought: ZooKeeper, Netty, `jackson-module-scala`, `scala-logging`, `scala-collection-compat`, `commons-validator`, metrics | `repofyr-kafka` depends on `kafka-clients` only | declare what you use |

`scala-xml` still arrives, now declared by `repofyr-core` at 2.5.0.

### 4.4 Embedded MongoDB

`repofyr-embedded-mongo` moved to `de.flapdoodle.embed.mongo` 5.0.0.
`EmbeddedMongo.start` and `EmbeddedMongo.stop` are unchanged and it still
starts MongoDB 7.0. If your tests call the flapdoodle API directly, two of its
packages were renamed: `de.flapdoodle.reverse` is now
`de.flapdoodle.commons.reverse`, and `de.flapdoodle.net` is now
`de.flapdoodle.commons.net`.

## 5. Upgrade recipe

1. Confirm MongoDB is 4.2 or newer and, if you publish to Kafka, that the
   brokers are 2.1 or newer.
2. Move the runtime to Java 21, or pull the 5.0.1 image.
3. If you build on Repofyr: set the version to 5.0.1, build on JDK 21, align
   json4s as in section 4.2, recompile, and run your tests.
4. Start the server against a copy of your configuration and call
   `[base]/metadata`, then each custom operation once.

## 6. Staying on 4.x

A deployment that cannot move to Java 21 stays on 4.1.0, which remains on
Maven Central and is tagged `v4.1.0` in the repository. It is the last 4.x
release. No 4.x maintenance line is kept, so fixes, security fixes included,
are released on 5.x only; see [`SECURITY.md`](../../SECURITY.md). Treat
staying on 4.1.0 as a way to schedule the upgrade, not as a place to remain.
