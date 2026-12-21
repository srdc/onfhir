# Changelog

User-visible changes to the Repofyr FHIR server.

Repofyr is versioned independently of the `io.onfhir` reusable libraries it
consumes. Both families started at 4.0.0, having been split out of a single
monorepo in that release, and each has moved on its own schedule since: server
4.1.0 was built against libraries 4.0.0. Both reach 5.0.0 with the move to
Java 21, which is a coincidence and not a coupling. The library version the
server builds against is the `onfhir.libs.version` property, never `revision`.

The seven server artifacts release together at one version, set by the
`revision` property in the root POM, as does `repofyr-embedded-mongo`:
nine published coordinates in all, counting the parent POM.
`repofyr-dev-server` is a development launcher and is not published.
Patches are fixes only, minors are additive, and a breaking change to a
server API, a configuration key, or a packaging convention occurs only in
a major release - where it additionally gets a migration guide under
`docs/migration/` ([4.x to 5.0](docs/migration/repofyr-4.x-to-5.0.md),
[onFHIR 3.x to 4.0](docs/migration/onfhir-3.x-to-repofyr-4.0.md)).

## 5.0.1 - Unreleased

### Fixed

- **The server no longer shuts itself down 15 minutes after it starts.**
  5.0.0 moved Akka from 2.8.5 to 2.8.8. Akka 2.8.8 has a license-key check:
  when `akka.license-key` is empty, it schedules `ActorSystem.terminate()` for
  15 minutes after the actor system starts. That stops the HTTP binding the
  same way an operator-initiated shutdown does, so the log shows
  `Closing OnFhir server...` with no error before it. Akka's own warning and
  error never reached the log because `akka.loglevel` was `OFF` (see Changed
  below). Every 5.0.0
  deployment without an Akka license key is affected, whatever its
  configuration or load.

  Akka is back at 2.8.5, the version 4.x ran on, which has no license-key
  check. Akka HTTP stays at 10.5.3. Upgrade any 5.0.0 deployment to 5.0.1.
  If you cannot do that right away, setting `akka.license-key` to a key from
  https://akka.io/key avoids the shutdown on 5.0.0.

### Changed

- **Akka's warnings and errors now appear in the Repofyr log.** `akka.loglevel`
  and `akka.stdout-loglevel` were `OFF`, which is why the shutdown above left
  no explanation. Both are now `WARNING`, and Akka logs through SLF4J
  (`akka.event.slf4j.Slf4jLogger`), so its messages go to the same Logback
  console and `logs/fhir-repository.log` output as the rest of the server,
  under the `akka` logger. The `akka` logger in `logback.xml` was already
  `WARN`. To go back to the old silence, set `akka.loglevel = "OFF"` and
  `akka.stdout-loglevel = "OFF"` in your configuration.

## 5.0.0 - 2026-12-17

Moves the server to Java 21 and to the `io.onfhir` libraries 5.0.0. No
configuration key, stored-data convention, REST behavior or `io.repofyr` API
was changed on purpose, and the server sources needed no change. It is a major
because a running deployment cannot absorb it silently: the JVM floor and the
MongoDB floor both rise, and code compiled against 4.x must be recompiled. See
the [migration guide](docs/migration/repofyr-4.x-to-5.0.md).

4.1.0 is the last 4.x release. No 4.x maintenance line is kept, and from this
release on fixes are published on 5.x only; see `SECURITY.md`.

### Changed

- **Breaking:** Repofyr requires Java 21 or newer to build and to run (class
  file version 65; 4.x targeted Java 11). The build states this up front
  through `maven-enforcer-plugin`. The container images are built on
  `eclipse-temurin:21-jre`, so a deployment that runs the published images
  needs no action for this.
- **Breaking:** the `io.onfhir` libraries move from 4.0.0 to 5.0.0, and json4s
  with them from 3.7.0-M11 to 4.0.7. json4s 4.0 relocated its AST types
  (`org.json4s.JsonAST$JObject` became `org.json4s.JObject`), and
  `io.onfhir.api.Resource` is one of them, so the binary signature of most
  methods that take or return FHIR content changed. Custom operation handlers
  and applications that embed a `repofyr-server-*` artifact must be recompiled;
  sources that import `org.json4s.JsonAST.*` still compile. See the
  [library migration guide](https://github.com/srdc/onfhir-libs/blob/v5.0.0/docs/migration/4.x-to-5.0.0.md).
- **Breaking:** the MongoDB driver moves from 5.1.3 to 5.16.0, which no longer
  connects to MongoDB servers older than 4.2 (5.1.3 accepted 3.6).
- **Breaking:** `repofyr-kafka` depends on `kafka-clients` 4.4.0 instead of the
  `kafka_2.13` 3.6.1 broker artifact. Repofyr only ever used the producer; the
  broker artifact brought ZooKeeper, Netty and other server-side libraries into
  the standalone jar and onto the classpath of every consumer. A project that
  relied on those arriving through Repofyr must declare them itself. Kafka 4.x
  clients do not talk to brokers older than 2.1. Topic names, the client id and
  the event payload are unchanged.
- `json4s-xml` is no longer on the classpath. Repofyr never used it; it arrived
  through `onfhir-common` 4.0.0, which has since dropped it. `scala-xml`, which
  FHIR XML support is built on, came the same way and is now declared by
  `repofyr-core` directly, at 2.5.0 (from 2.2.0).
- Jackson moves from 2.12.2 to 2.21.9, the version the libraries are built
  with, and is managed for the whole reactor so that no other dependency can
  select an older one. Scala moves from 2.13.16 to 2.13.18, and the ANTLR
  runtime that FHIRPath parsing needs from 4.7 to 4.13.1.
- Other runtime dependency updates: Akka 2.8.5 to 2.8.8, Logback 1.6.3 to
  1.6.8, `nimbus-jose-jwt` 9.37.3 to 10.11, `oauth2-oidc-sdk` 11.9.1 to
  11.39.1, commons-io 2.18.0 to 2.22.0, commons-text 1.13.0 to 1.15.0,
  slf4j-api 2.0.18 to 2.0.20 and Typesafe config 1.4.3 to 1.4.10. Akka HTTP
  stays at 10.5.3.
- `repofyr-embedded-mongo` moves to `de.flapdoodle.embed.mongo` 5.0.0 (from
  4.18.1). It still starts MongoDB 7.0, and `EmbeddedMongo.start` and `stop`
  are unchanged.
- FHIRPath, through library release 4.0.1 which 4.1.0 did not include: a
  number written without a fractional part now reports zero decimal places
  instead of one, so `2.lowBoundary()` answers `1.5` rather than `1.95` and the
  quantity literal `1 'U'` no longer renders as `1.0 'U'`. Numbers written with
  a decimal point are unaffected. Search parameter definitions and profile
  constraints that depend on `~`, `toString()`, `lowBoundary()` or
  `highBoundary()` of integral values should be re-checked.

### Fixed

- FHIRPath no longer loses precision on integral values above 2^53. They were
  read through a `Double`, so distinct `integer64` values could compare equal
  and render as the same string without an evaluation error. Fixed in the
  libraries in 4.0.1.

### Security

- The updates close published advisories in dependencies that 4.x shipped in
  the standalone jar and the container images: those against Jackson 2.12.2;
  CVE-2026-35554, CVE-2025-27817, CVE-2024-31141 and CVE-2026-33558 in
  `kafka-clients` 3.6.1; CVE-2024-57699 in `json-smart`; and CVE-2025-53864 in
  `nimbus-jose-jwt`. Dropping the Kafka broker artifact also removes
  ZooKeeper 3.8.3, Netty 4.1.94, commons-beanutils 1.9.4 and jose4j 0.9.3, each
  of which has advisories of its own, from the distribution. The compression
  codecs the Kafka client brings are held at patched releases in the
  standalone jar (snappy-java 1.1.10.12, lz4-java 1.11.4).

## 4.1.0 - 2026-11-05

### Added

- **Patient `$purge` operation** (`POST [base]/Patient/[id]/$purge`), for
  GDPR-style erasure. It implements
  `http://hl7.org/fhir/OperationDefinition/Patient-purge`, defined in the FHIR
  6.0.0-ballot3 build, for **R4 and R5**; STU3 is not supported. Unlike a FHIR
  delete, which moves the content to history, `$purge` permanently removes every
  current and historical version of the Patient and of the resources in its
  Patient compartment, and publishes no resource events. `AuditEvent` and
  `Group` are excluded, the first to keep the audit trail and the second because
  a Group is shared by its members; the Patient itself is matched by id only,
  not through `Patient.link`. The call answers `200` with an OperationOutcome
  listing the removed versions per resource type, and `404` for an unknown or
  already purged patient. It is synchronous; the asynchronous pattern is not
  supported.

  The operation is opt-in: neither the R4 nor the R5 base definitions contain
  it, so a deployment enables it by putting the `patient-purge.json`
  OperationDefinition shipped in `repofyr-operations` into its
  `fhir.initialization.operations-path` folder and declaring the operation on
  the Patient resource of its CapabilityStatement. The CapabilityStatement must
  also declare the Patient compartment
  (`http://hl7.org/fhir/CompartmentDefinition/patient` under
  `rest.compartment`), otherwise the call answers `405`. The default R5
  CapabilityStatement does not declare it. Every search parameter through which
  a purged resource type joins the compartment (for example `Condition.asserter`)
  must be declared too: before deleting anything the call checks this, and
  answers `501` naming the missing parameters rather than purging only part of
  the patient's data.

### Changed

- Runtime dependency updates: Logback 1.4.14 to 1.6.3 and Apache Commons Lang
  3.17.0 to 3.20.0. Logback is bundled in the standalone JAR and the container
  images, so a deployment that supplies its own `logback.xml` should confirm it
  still loads; no configuration key or logger name changed. The test-only
  specs2 dependency moved from 4.20.4 to 4.23.0.

## 4.0.1 - 2026-08-18

### Fixed

- **The `repofyr-server-*` artifacts are usable as Maven dependencies again.**
  In 4.0.0 all three published a dependency-reduced POM that declared no
  compile dependencies at all: no `repofyr-core`, no `io.onfhir`, no Akka, no
  MongoDB driver. Declaring
  `io.repofyr:repofyr-server-r4_2.13:4.0.0` resolved to exactly one artifact
  where it should resolve 106, so it failed at runtime with
  `NoClassDefFoundError`. The same coordinate at 4.0.1 resolves the full
  server stack.

  `maven-shade-plugin` defaults `createDependencyReducedPom` to true, which is
  correct when the uber jar is the published artifact. Here it is not: the uber
  jar carries its own `finalName` and is never attached, so the published
  artifact is the thin module jar and the reduced POM disclaimed dependencies
  it genuinely needs. The three server modules now set the flag to false, as
  `repofyr-dev-server` already did.

  **4.0.0 is unusable as a Maven dependency and cannot be fixed in place**, a
  published release being immutable. Use 4.0.1. Unaffected by the defect, and
  so unaffected by this release: the standalone jar and the container images,
  which bundle everything into the uber jar; and `repofyr-core`, whose POM was
  always complete, so embedding through it worked at 4.0.0.

- `scripts/check-staged-release.ps1` now asserts that each `repofyr-server-*`
  POM declares `repofyr-core` and more than two non-test dependencies. The gate
  passed 4.0.0 because it inspected licences, signatures, JARs and
  `${revision}` but never looked at dependencies at all.

### Changed

- Published JARs and the shaded standalone JAR record `Implementation-Version`
  and `Specification-Version` in their manifests, and both container images
  carry the OCI `org.opencontainers.image.*` labels. Given a running container
  there was previously no way to tell which build it was.
- `docker/build.sh` tags each image with an immutable `<version>-<release>` tag
  alongside the floating `<release>` tag, and covers STU3, which it never did.

## 4.0.0 - 2026-08-17

First release of the FHIR server as Repofyr. Through 3.x one repository
produced both the reusable onFHIR libraries and the server built on them.
In 4.0.0 the two were split into independently versioned families: the
libraries continue as `io.onfhir` under Apache-2.0 from
[`srdc/onfhir-libs`](https://github.com/srdc/onfhir-libs), and the server
continues here as `io.repofyr` under GPL-3.0.

**The `io.onfhir` server artifact line ends at 3.x.** There is no
`io.onfhir:onfhir-server-r4:4.x` and there never will be. This is an
intentional major release; the complete upgrade path is in the
[migration guide](docs/migration/onfhir-3.x-to-repofyr-4.0.md).

The rename is a rename. It changes Maven coordinates, Scala package names,
the standalone jar name, and the container image tags. It changes nothing a
running deployment stores or transmits - see "Unchanged (deliberate)"
below.

### Added

- Test coverage across the reactor, 251 tests to 334. `repofyr-event` had none
  and now round-trips every event type through `InternalJsonMarshallers`,
  pinning that the emitted type hint is the simple class name so a 3.x consumer
  reads 4.0.0 Kafka payloads unchanged despite the package rename.
  `repofyr-server-r5` and `repofyr-server-stu3` gained boot smoke tests that
  start a server on embedded MongoDB, assert the served CapabilityStatement
  `fhirVersion`, and round trip create/read/search/delete - the class of test
  that catches a packaged-resource lookup break like the STU3 startup defect
  fixed in this release. `repofyr-server-r4` gained endpoint coverage for the
  `$validate` and `$meta` operations, plus a suite that reflectively resolves
  every entry of the default operation dispatch table, since those handler
  class names are strings no compiler checks.
- `repofyr-embedded-mongo` and `repofyr-dev-server`. The first starts an
  embedded MongoDB for development and tests; the second is a runnable
  development server that starts one and boots Repofyr for a chosen FHIR
  release against it, defaulting to R5:
  `mvn -pl repofyr-dev-server -am exec:java -Dexec.args=r4`.
  `repofyr-dev-server` is a development convenience and is not published.
- `Onfhir.apply` accepts `onShutdown: Seq[() => Unit]`, run after the HTTP
  binding has drained and before the actor system terminates. It exists so a
  resource started alongside the server outlives every in-flight request; a JVM
  shutdown hook would race Akka's own `CoordinatedShutdown` instead. The
  parameter defaults to `Nil`, so existing callers are unaffected.
- **TLS is configured through `SSL_KEYSTORE` and `SSL_KEYSTORE_PASSWORD`**,
  read from the environment by the shipped configuration. Naming a keystore is
  what enables TLS; there is no separate switch. Both work outside a container
  as well, the server reading them directly rather than through the Docker
  entrypoint. They replace `USE_SSL` - see Removed.
- **MongoDB credentials can be supplied through the environment**, as
  `DB_USERNAME`, `DB_PASSWORD` and `DB_AUTHDB`. They are read by the shipped
  configuration rather than mapped onto JVM system properties like the other
  container settings, because system properties are visible in the process list
  to anything sharing the container - no place for a database password. A
  secured external MongoDB therefore needs no configuration file at all:
  `docker run -e DB_HOST=... -e DB_USERNAME=... -e DB_PASSWORD=... srdc/repofyr:r4`.
- The container images declare a `HEALTHCHECK` that requests the
  CapabilityStatement, so a container reports healthy only once configuration
  has loaded and the database has answered - not merely once the port is open.
  Both Dockerfiles already installed curl for a healthcheck that did not exist.
- `docker-compose.yml` takes the image tag from `REPOFYR_TAG`, defaulting to
  `r4`, so one compose file serves all three FHIR releases instead of needing
  the `image:` line edited.
- A `.dockerignore`. `Dockerfile-buildJar` does `COPY . ./`, which was sending
  roughly a gigabyte of `.git` and build output to the daemon.
- Published jars now carry the GPL-3.0 license text at `META-INF/LICENSE`.
- Each of the seven module POMs publishes its own `<name>` and
  `<description>`. Previously all seven inherited only the parent's, so
  every published POM described the same thing.
- `docs/migration/onfhir-3.x-to-repofyr-4.0.md` - the complete server-side
  upgrade path from onFHIR 3.x, with the coordinate table, the package
  rename tables, and an ordered upgrade recipe.
- `docs/release/known-limitations.md` - the deliberate, documented gaps in
  this release, with what to do instead for each.
- Typed, grouped server settings in `io.repofyr.config`: `ServerSettings`,
  `SslSettings`, `InternalApiSettings`, `MongoDbSettings`,
  `MongoDbPoolingSettings`, `FhirInitializationSettings` and `BulkSettings`.
  Each is a case class with a `Standard` preset and a `fromConfig` companion
  that reads an already-scoped subtree, so an embedder can build them from its
  own configuration layout instead of relying on `OnfhirConfig` loading the
  application config globally.

### Changed

- **A deployment's configuration file now layers over Repofyr's defaults
  instead of replacing them.** Those defaults ship as `repofyr-reference.conf`
  in `repofyr-core` rather than as an `application.conf`, and `OnfhirConfig`
  assembles four layers, highest precedence first: JVM system properties, the
  deployment's own `application.conf` or the file named by `-Dconfig.file`,
  `repofyr-reference.conf`, then the `reference.conf` of every library on the
  classpath.

  Typesafe Config's `config.file` *replaces* the `application.conf` lookup
  rather than merging with it, so through 3.x a deployment that supplied its
  own file silently discarded every shipped default and had to restate all of
  them. That is why the Docker sample was a 268-line copy of the full file: it
  had no choice. A configuration file now carries only the keys it changes and
  picks up new defaults on upgrade rather than drifting from them. The three
  test configurations and the Docker sample shrank accordingly, and the sample
  lost a `kafka` block that had been naming keys the server stopped reading.

  The defaults are deliberately not in a plain `reference.conf`: there the
  `akka.*` entries would be peers of Akka's own reference rather than overrides
  of it, and the winner would follow classpath order - which resolves one way
  on a plain classpath and the opposite way in a shaded jar, where the
  references are concatenated and the last assignment wins.

  Nothing needs editing to keep working: a self-contained 3.x file still sets
  everything it always set. See section 7 of the migration guide.
- **`fhir.search-handling` moved to `fhir.default.search-handling`**, joining
  `return-preference` - both are defaults for the `Prefer` header. The old key
  is still read when the new one is absent, with a deprecation warning, so
  existing configuration keeps working. The value may now be written as the
  bare token (`strict`) as well as the full header code (`handling=strict`);
  the bare form is canonical and matches its neighbour. See section 2 of the
  migration guide.
- **`OnfhirConfig` exposes typed groups instead of per-key accessors.** It now
  builds the FHIR settings with the `fromConfig` companions in
  `io.onfhir.config` (`onfhir-common` 4.0.0) rather than mapping roughly twenty
  raw keys by hand, and slices the server-owned sections into the typed groups
  listed above. Its public surface drops from 62 members to 18: the nine
  groups, plus the settings that belong to no section.

  Every per-key accessor for a grouped setting is **removed**, not deprecated.
  Embedders reading them must move to the group, for example
  `OnfhirConfig.baseUri` to `OnfhirConfig.serverSettings.baseUri`,
  `OnfhirConfig.mongodbHosts` to `OnfhirConfig.mongoDbSettings.hosts`, and
  `OnfhirConfig.conformancePath` to
  `OnfhirConfig.fhirInitializationSettings.conformancePath`. This is a
  source-level change only: no configuration key changed name or meaning, so no
  deployment configuration needs editing.

- **Maven coordinates.** The seven server modules move from
  `io.onfhir:onfhir-*` to `io.repofyr:repofyr-*_2.13`: `repofyr-event`,
  `repofyr-core`, `repofyr-operations`, `repofyr-kafka`,
  `repofyr-server-r4`, `repofyr-server-r5`, and `repofyr-server-stu3`,
  under the new parent `io.repofyr:repofyr-parent`.
- **Scala packages.** A server-owned type moves from `io.onfhir.X` to
  `io.repofyr.X`, keeping its simple name. Library types stay in
  `io.onfhir.*`, so this is **not** a global find-and-replace: 16 package
  names now exist in both families, and an import from one of them may have
  to become two. See section 4 of the migration guide.
- **Reusable code is now an external dependency.** The models, client,
  FHIRPath, query, configuration, expression, validation, template-engine,
  and FHIR release parser code is consumed as released `io.onfhir:*:4.0.0`
  artifacts instead of being built here. Its own changes are listed in the
  [onfhir-libs changelog](https://github.com/srdc/onfhir-libs/blob/master/CHANGELOG.md)
  and
  [migration guide](https://github.com/srdc/onfhir-libs/blob/master/docs/migration/3.x-to-4.0.0.md).
- **Operation handler class names in `OperationDefinition.name` must be
  edited by hand.** That value is a fully qualified class name held as a
  plain string and instantiated reflectively, so nothing in a build flags
  it. Any value beginning `io.onfhir.operation.` must become
  `io.repofyr.operation.` - in your operation definitions folder, in server
  configuration, and in any OperationDefinition already persisted in
  MongoDB. Operation canonical URLs are unchanged, including
  `http://onfhir.io/fhir/OperationDefinition/import`. This is the single
  most likely thing to break an otherwise clean upgrade.
- `DEFAULT_IMPLEMENTED_FHIR_OPERATIONS` moved from `io.onfhir.api` in
  `onfhir-common_2.13` to `io.repofyr.operation.DefaultOperationHandlers`
  in `repofyr-core_2.13`.
- `SubscriptionUtil` is no longer constructed directly. Obtain it from
  `IFhirServerConfigurator.getSubscriptionUtil(fhirConfig,
  subscriptionSettings, defaultSearchHandling)`. Anyone implementing
  `IFhirServerConfigurator` must now provide that method.
- `KafkaEventProducer.props` and the `KafkaEventProducer` constructor take
  `(KafkaConfig, Boolean, Resource => FhirSubscription)` instead of a
  `FhirServerConfig`. The Kafka module now reads nothing from the
  `OnfhirConfig` singleton and carries no FHIR release dependency - it
  never parses a `Subscription` itself, it calls the injected parser.
- `ResourceChecker` takes `(FhirServerConfig, FhirEndpointSettings)`
  instead of reaching for a singleton.
- **Packaging.** The shaded executable jar is
  `repofyr-server-standalone.jar` (was `onfhir-server-standalone.jar`), the
  main classes are `io.repofyr.{r4,r5,stu3}.Boot`, and the container images
  are `srdc/repofyr:{r4,r5}` (were `srdc/onfhir:{r4,r5}`). Everything
  inside the container is unchanged, so repointing the image tag is the
  whole change.
- `repofyr-server-r5` parses foundation resources with `R5Parser` from
  `io.onfhir:onfhir-r5_2.13` rather than `R4Parser`. `R5Parser` extends
  `R4Parser` with an identical constructor and no overrides, so behavior is
  unchanged; R5 simply gains a real extension point.
- The `release` profile no longer publishes on its own. `autoPublish` is
  `false` and `waitUntil` is `validated`, so `mvn -Prelease deploy` uploads
  and validates a deployment but never releases it. Promotion is a
  deliberate act in the Central portal.
- Scala sources compile with `-release 11`, so a build on a newer JDK
  cannot silently emit bytecode that fails at runtime on Java 11.
- The `db-index-conf` comment in the shipped configuration named a module and a
  file that no longer exist. It now names
  `repofyr-server-r4/db-index-conf-r4.json`.

### Removed

- **The `USE_SSL` environment variable**, replaced by `SSL_KEYSTORE` and
  `SSL_KEYSTORE_PASSWORD`. It set `spray.can.server.ssl-encryption`, a key Akka
  HTTP has never read, and hardcoded both a keystore path belonging to a
  different product (`/pds/ssl/keystore.jks`) and the built-in default password.
  So it enabled TLS only for a deployment that happened to mount a keystore at
  that exact path under that exact password. Anyone doing so should set the two
  new variables instead; see section 7 of the migration guide.
- **Embedded MongoDB is no longer part of the runnable servers.**
  `io.onfhir.db.EmbeddedMongo` was compile-scoped in the core module, so it
  shipped inside every standalone jar and reached every consumer embedding
  `repofyr-core` - a component whose job is downloading a `mongod` binary over
  the network and executing it. It moved to `repofyr-embedded-mongo` as
  `io.repofyr.embedded.EmbeddedMongo`, and no `repofyr-server-*` artifact
  depends on it.

  `mongodb.embedded = true` against a standalone server is now rejected at
  startup, naming `repofyr-dev-server` as the replacement, rather than silently
  starting without a database and failing later on a connection timeout. The
  `DB_EMBEDDED` environment variable is gone from the Docker entrypoint; the
  shipped `docker-compose.yml` is unaffected, having always run a real `mongo`
  service.
- Embedded FHIR definitions from the R4 and R5 server modules -
  `conformance-statement-rX.json` and `definitions-rX.json.zip`, 18.3 MB of
  duplicated resources. They now come from the resources-only
  `io.onfhir:onfhir-definitions-r4` and `-r5` artifacts, which carry no
  `_2.13` suffix and resolve at `${onfhir.libs.version}`. Both files still
  load by the same bare classpath name, so nothing changes for an operator.
  If you customize the build, keep the definitions dependency at **compile**
  scope: `provided` or `test` passes every test and then produces a
  standalone jar with no definitions in it, which fails at startup.

### Fixed

- **The shipped `docker-compose.yml` could not start the server at all.** Its
  MongoDB healthcheck invoked the legacy `mongo` shell, which MongoDB removed
  in 6.0 and the pinned `mongo:7.0` image does not carry, so every probe exited
  127, the container was marked unhealthy, and the `service_healthy` dependency
  meant the FHIR server never started. The probe now uses `mongosh`, and gains
  a `start_period` so a slow first start is not counted against it.
- **MongoDB credentials were ignored unless `authdb` was also set.** The client
  required all three of `username`, `password` and `authdb` before it would
  authenticate, so the natural configuration - a user name and a password -
  produced an unauthenticated client and an authentication error from MongoDB
  naming neither the missing key nor the cause. `authdb` is now optional and
  defaults to `admin`. The decision moved into `MongoCredentialSupport`, which
  unlike `MongoDB` can be tested without opening a connection pool.

- **STU3 audit records now carry their entities.** `STU3AuditCreator` built the
  `entity` element with `auditRecord ~ ("entity" -> allEntities)` and discarded
  the result instead of assigning it, so no STU3 AuditEvent ever recorded the
  resource touched, the patient concerned, or the enclosing batch - the elements
  were computed on every interaction and thrown away. Separately,
  `createQueryEntity` was written but never called, so a search recorded nothing
  about what was searched for, where R4 records it. Both are fixed, and
  `STU3AuditCreatorTest` covers them; the audit creators had no tests at all,
  which is why two defects sat in one method.

- **`$meta-delete` now removes what it is asked to remove.** It was broken four
  ways over: it derived the entries to delete from `storedMeta diff
  submittedMeta`, whose `deleted` component is the complement of the request,
  so a request naming exactly the tag to remove deleted nothing; it cast absent
  meta categories and array nodes to the wrong JSON types, returning HTTP 500
  with no OperationOutcome; and it read the resource without excluding internal
  fields, so the replace was rejected for altering the immutable `_id`.
- **`fhir.auditing.repository = "none"` no longer logs an error per
  interaction.** The value is documented as "no auditing" but had no case in
  the dispatch, so it fell through to the unknown-mode branch. Auditing was off
  either way; the log was pure noise, 303 lines in one test run.
- `FhirPatternEvent` is registered with the event type hints. It was the one
  `IFhirEvent` missing from them, so it serialized without a hint and could not
  be read back. Nothing publishes it yet, which is why it went unnoticed.
- `repofyr-core`, `repofyr-operations` and `repofyr-server-stu3` declare
  `<testSourceDirectory>` rather than leaving it commented out. Scala tests
  compiled anyway through the scala-maven-plugin `add-source` goal, but a Java
  test source in those modules would have been skipped silently.
- **STU3 summarized responses carry the STU3 code system in the SUBSETTED
  tag.** `FhirSTU3Configurator` overrides
  `FHIR_SUMMARIZATION_INDICATOR_CODE_SYSTEM` to
  `http://hl7.org/fhir/v3/ObservationValue`, but
  `BaseFhirServerConfigurator.initializeServerPlatform` never copied that field
  onto the `FhirServerConfig` that `FHIRServerUtil` reads - it copied the
  sibling `FHIR_*` fields and skipped this one - so the override was inert and
  STU3 emitted the R4-era `terminology.hl7.org` system. An STU3 client matching
  on the tag `system` rather than its `code` will see the corrected value. R4
  and R5 are unaffected: their configured value already equalled the
  `FhirServerConfig` default.

- **STU3 servers start with the packaged classpath defaults.**
  `repofyr-server-stu3` shipped `conformance-statement.json`,
  `definitions.json.zip`, and `db-index-conf.json`, but
  `FhirSTU3Configurator` reports its release as `STU3` and therefore
  derived a `-stu3` suffixed name for all three lookups, so startup threw.
  The names now line up: the first two come from
  `io.onfhir:onfhir-definitions-stu3` as `conformance-statement-stu3.json`
  and `definitions-stu3.json.zip`, and the module's own index
  configuration was renamed to `db-index-conf-stu3.json`. A deployment that
  overrode `fhir.initialization.index-conf-path` to a filesystem path was
  never affected and still is not; a deployment carrying a local workaround
  for this can drop it. The defect predates the split.

### Unchanged (deliberate)

An existing deployment's configuration files, MongoDB database, and Kafka
wire traffic keep working untouched. Every runtime configuration key,
persistence identifier, topic name, and stored-data convention deliberately
keeps its existing name and value: every `application.conf` key, the
`onfhir.subscription` topic and `kafka.client.id = onfhir`, the
`mongodb.db = onfhir` default, the log file paths, the default keystore
password, `ONFHIR_HOME` and `/usr/local/onfhir`, the Docker volume and
service names, the `io.onfhir.path` and `io.onfhir.validation` Logback
logger names, and the operation canonical URLs.

The two logger names are correct as written - they target loggers inside
the library artifacts, which kept their `io.onfhir` packages. Do not "fix"
them to `io.repofyr`.

Kafka event payloads carry no package prefix either: the serializer uses
json4s `ShortTypeHints`, which emits simple class names, so producers and
consumers can be upgraded independently and in any order.

The full list is in
[section 2 of the migration guide](docs/migration/onfhir-3.x-to-repofyr-4.0.md#2-what-did-not-change).
There is no schema change, no config rewrite, no topic rename, and no data
backfill in this upgrade.
