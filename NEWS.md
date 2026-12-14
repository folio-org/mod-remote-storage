## 4.0.3 2026-12-14

### Tech Debt
* [MODRS-276](https://folio-org.atlassian.net/browse/MODRS-276) - Use folio-spring-parent to pin Liquibase to 4.33.0 to resolve the Liquibase 5 licensing issue

### Dependencies
* Replace spring-boot-starter-parent 4.1.1 with folio-spring-parent 10.0.4 (Spring Boot 4.1.3)
* Bump folio-spring-base, folio-spring-system-user and folio-spring-testing from 10.0.1 to 10.0.4
* Pin liquibase-core to 4.33.0

## 4.0.2 2026-10-21

### Breaking changes
* [MODRS-267](https://folio-org.atlassian.net/browse/MODRS-267) Migrate to Spring Boot v4.1.1

## 4.0.1 2026-09-25

### Bug fixes
* [MODRS-180](https://folio-org.atlassian.net/browse/MODRS-180) - Make use of effective call number instead of item call number

### Features
* [MODRS-259](https://folio-org.atlassian.net/browse/MODRS-259) - Update the remote storage connector names for Dematic systems

## 4.0.0 2026-04-16

### Breaking changes
* Migrate to Spring Boot v4.0.5 ([MODRS-251](https://folio-org.atlassian.net/browse/MODRS-251))
* Item Storage API version update from 10.1 to 11.0 ([MODRS-243](https://folio-org.atlassian.net/browse/MODRS-243))

### New APIs versions
* Requires `item-storage v11.0`

### Features
* Remove custom TenantController and use folio-provided Tenant API 2.0 ([MODRS-250](https://folio-org.atlassian.net/browse/MODRS-250))
* Use GitHub Workflows for Maven ([MODRS-253](https://folio-org.atlassian.net/browse/MODRS-253))
* Add config file for dependabot, CODEOWNERS and pull request template ([MODRS-241](https://folio-org.atlassian.net/browse/MODRS-241))

### Bug fixes
* Performance issue - Search of item_notes without index on item_id ([MODRS-223](https://folio-org.atlassian.net/browse/MODRS-223))
* Fixed 'management.endpoint.loggers.access' uses an incompatible target type ([MODRS-238](https://folio-org.atlassian.net/browse/MODRS-238))
* Add missing permission to system user ([MODRS-242](https://folio-org.atlassian.net/browse/MODRS-242))
* Add log-record-event missing module permissions ([MODRS-248](https://folio-org.atlassian.net/browse/MODRS-248))
* Sensitive data in logs cleanup ([MODRS-229](https://folio-org.atlassian.net/browse/MODRS-229))

### Tech Debt
* Migrate from OpenFeign to Spring HTTP Exchange interfaces ([MODRS-251](https://folio-org.atlassian.net/browse/MODRS-251))
* Remove custom TenantController in favor of folio-spring-base provided one ([MODRS-250](https://folio-org.atlassian.net/browse/MODRS-250))
* Remove Feign client interceptor, request logger, and EnrichHeadersClient ([MODRS-251](https://folio-org.atlassian.net/browse/MODRS-251))
* Simplify Dockerfile and remove run.sh ([MODRS-251](https://folio-org.atlassian.net/browse/MODRS-251))

### Dependencies
* Bump `spring-boot` from `3.4.3` to `4.0.5`
* Bump `folio-spring-support` from `9.0.0` to `10.0.0`
* Bump `folio-util` from `35.4.0` to `36.0.0`
* Bump `openapi-generator` from `7.6.0` to `7.21.0`
* Bump `mod-pubsub-client` from `2.16.0` to `2.16.3`
* Bump `jsonschema2pojo-maven-plugin` from `1.2.2` to `1.3.3`
* Replace `wiremock-standalone` with `folio-spring-testing`
* Replace `hibernate-jpamodelgen` with `hibernate-processor`
* Add `lombok-mapstruct-binding` `0.2.0`
* Remove `embedded-database-spring-test`
* Remove `jackson-dataformat-xml`

---

## 3.4.3 2025-05-19

* [MODRS-238](https://folio-org.atlassian.net/browse/MODRS-238) - Fix Spring Bootstrap issue 'management.endpoint.loggers.access' uses an incompatible target type

## 3.4.2 2025-05-14

* [MODRS-223](https://folio-org.atlassian.net/browse/MODRS-223) - Performance issue - Search of item_notes without index on item_id

## 3.4.1 2025-03-20

* [MODRS-232](https://folio-org.atlassian.net/browse/MODRS-232) - Bump wiremock-standalone from 3.4.2 to 3.12.1

## 3.4.0 2025-03-13

* [FOLIO-3944](https://folio-org.atlassian.net/browse/FOLIO-3944) - Upgrade the Actions used by API-related GitHub Workflows
* [FOLIO-4216](https://folio-org.atlassian.net/browse/FOLIO-4216) - Update to mod-remote-storage Java 21 (Java and spring boot version upgrade)

## 3.3.4 2025-01-21

* [MODRS-225](https://folio-org.atlassian.net/browse/MODRS-225) - Add missing required interfaces to Module Descriptor

## 3.3.3 2024-12-20

* [MODRS-221](https://folio-org.atlassian.net/browse/MODRS-221) - Spring Boot 3.3.6, tomcat-embed-core 10.1.33: CVE-2024-52317

## 3.3.2 2024-12-02

* [MODRS-219](https://folio-org.atlassian.net/browse/MODRS-219) - Update permission after mod-circulation permission changes

## 3.3.1 2024-11-19

* [MODRS-216](https://folio-org.atlassian.net/browse/MODRS-216) - Make pubsub permission changes.

## 3.3.0 2024-10-30

* [MODRS-200](https://folio-org.atlassian.net/browse/MODRS-200) - API version update
* [EUREKA-225](https://folio-org.atlassian.net/browse/EUREKA-225) - Update module descriptors to use the "metadata" field
* [MODRS-204](https://folio-org.atlassian.net/browse/MODRS-204) - SYSTEM_USER env var is not taking affect
* [MODRS-206](https://folio-org.atlassian.net/browse/MODRS-206) - Missing required interfaces in Module Descriptor
* [MODRS-210](https://folio-org.atlassian.net/browse/MODRS-210) - inventory API version update
* [MODRS-207](https://folio-org.atlassian.net/browse/MODRS-207) - Update module permissions in the ModuleDescriptor
* [MODRS-205](https://folio-org.atlassian.net/browse/MODRS-205) - Review and cleanup Module Descriptors for mod-remote-storage
* [MODRS-211](https://folio-org.atlassian.net/browse/MODRS-211) - Update Spring support version for Ramsons
* [MODRS-205](https://folio-org.atlassian.net/browse/MODRS-205) - Review and cleanup Module Descriptors for mod-remote-storage
* [PR 212](https://github.com/folio-org/mod-remote-storage/pull/212) - hazelcast-fix-custom-cluster-name: custom hazelcast cluster-name is set (#212)

## 3.2.1

* [MODRS-207](https://folio-org.atlassian.net/browse/MODRS-207) Upgrade `holdings-storage` to 8.0

## 3.2.0 2024-03-21

MODRS-185: Spring Boot 3.1.5, Kafka 3.5.1, mod-pubsub-client 2.12.2
MODRS-19: hazelcast 5.3.6 fixing org.json:json OOM CVE-2023-5072
MODRS-186: Make system user creation optional
MODRS-194 Upgrading dependencies for Quesnelia (#200)

## 3.0.1 2023-12-13

* [MODRS-185](https://issues.folio.org/browse/MODRS-185) - Spring Boot 3.1.5, Kafka 3.5.1, mod-pubsub-client 2.12.2
* [MODRS-190](https://issues.folio.org/browse/MODRS-190) - hazelcast 5.3.6 fixing org.json:json OOM CVE-2023-5072
* [MODRS-186](https://issues.folio.org/browse/MODRS-186) - Make system user creation optional

## 3.0.0 2023-10-12

* [MODRS-184](https://issues.folio.org/browse/MODRS-184) - Upgrade dependencies for Poppy
* [MODRS-183](https://issues.folio.org/browse/MODRS-183) - Upgrade Spring boot starter parent version
* [MODRS-182](https://issues.folio.org/browse/MODRS-182) - Update folio spring base version and folio spring system user version
* [MODRS-142](https://issues.folio.org/browse/MODRS-142) - Implement refresh token rotation
* [MODRS-178](https://issues.folio.org/browse/MODRS-178) - Missing Permission to Inventory
* [MODRS-166](https://issues.folio.org/browse/MODRS-166) - FolioContext logic refactoring
* [MODRS-163](https://issues.folio.org/browse/MODRS-163) - Change spelling of fulfillment parameter in requests
* [MODRS-161](https://issues.folio.org/browse/MODRS-161) - Spring Boot 3.0.5

## 2.0.2 2023-03-20
* [MODRS-157](https://issues.folio.org/browse/MODRS-157) - Postgresql 42.5.4 fixing Information Exposure and Socket Resource Leak
* [MODRS-158](https://issues.folio.org/browse/MODRS-158) - apt upgrade - OpenSSL 3.0.8 fixing 8 vulns

## 2.0.1 2023-03-10

* [BF-459](https://issues.folio.org/browse/BF-459) - Fix the mod-remote-storage /admin/health endpoint

## 2.0.0 2023-02-23

* [MODRS-119](https://issues.folio.org/browse/MODRS-119) - Logging improvement
* [MODRS-140](https://issues.folio.org/browse/MODRS-140) - Logging improvement - Configuration
* [MODRS-146](https://issues.folio.org/browse/MODRS-146) - Update to Java 17
* [MODRS-147](https://issues.folio.org/browse/MODRS-147) - Update the module to Spring boot v3.0.0 and identify issues
* [MODRS-148](https://issues.folio.org/browse/MODRS-148) - Endpoint /remote-storage/pub-sub-handlers/log-record-event returns 500
* [MODRS-150](https://issues.folio.org/browse/MODRS-150) - Align the module with API breaking change
* [MODRS-156](https://issues.folio.org/browse/MODRS-156) - Build failing due to dependency issue


## 1.7.0 Released
This release contains module upgrades

[Full Changelog](https://github.com/folio-org/mod-remote-storage/compare/v1.6.0...v1.7.0)

* [MODRS-138](https://issues.folio.org/browse/MODRS-138) - mod-remote-storage: spring upgrade
* [MODRS-133](https://issues.folio.org/browse/MODRS-133) - Supports users interface versions 15.3 16.0

## 1.6.0 Released
This release was primarily focused on minor improvements

[Full Changelog](https://github.com/folio-org/mod-remote-storage/compare/v1.5.0...v1.6.0)

### Technical tasks
* [MODRS-124](https://issues.folio.org/browse/MODRS-124) - Remove org.json:json, license is not open source
* [MODRS-118](https://issues.folio.org/browse/MODRS-118) - mod-remote-storage: folio-spring-base v4.1.0 update

### Tech debts
* [MODRS-130](https://issues.folio.org/browse/MODRS-130) - Close FolioExecutionContext if it is opened

## 1.5.0 Released
This release was focused on minor improvements and bug fixes

[Full Changelog](https://github.com/folio-org/mod-remote-storage/compare/v1.4.2...v1.5.0)

### Technical tasks
* [MODRS-116](https://issues.folio.org/browse/MODRS-116) - mod-remote-storage: folio-spring-base v3 update

### Stories
* [MODRS-115](https://issues.folio.org/browse/MODRS-115) - Support circulation interface v13
* [MODRS-102](https://issues.folio.org/browse/MODRS-102) - Add Notes field to remote storage API output
* [MODRS-101](https://issues.folio.org/browse/MODRS-101) - Update sample/testing data

### Bug fixes
* [MODRS-114](https://issues.folio.org/browse/MODRS-114) - mod-remote-storage fails to recover from invalid token
* [MODRS-104](https://issues.folio.org/browse/MODRS-104) - Accessioning holdings & items to remote storage fails when no order record is present
* [MODRS-103](https://issues.folio.org/browse/MODRS-103) - Kiwi R3 2021 - Log4j vulnerability verification and correction
* [MODRS-94](https://issues.folio.org/browse/MODRS-94) - Improve remote storage accessioning process

## 1.4.0 Released
The primary focus of this release was to fix bugs, provide sample data for caiaisoft module

[Full Changelog](https://github.com/folio-org/mod-remote-storage/compare/v1.3.2...v1.4.0)

### Technical tasks
* [MODRS-85](https://issues.folio.org/browse/MODRS-85) - mod-remote-storage: folio-spring-base v2 update
* [MODRS-79](https://issues.folio.org/browse/MODRS-79) - mod-remote-storage unavailable in snapshot environments

### Stories
* [MODRS-82](https://issues.folio.org/browse/MODRS-82) - Make system user updatable
* [MODRS-74](https://issues.folio.org/browse/MODRS-74) - Implement endpoint to mark item as missing by barcode
* [MODRS-71](https://issues.folio.org/browse/MODRS-71) - Kafka Topics should use ENV variable and tenant id in their naming convention
* [MODRS-64](https://issues.folio.org/browse/MODRS-64) - align dependency versions affected by Inventory's Optimistic Lockings
* [MODRS-63](https://issues.folio.org/browse/MODRS-63) - Create sample data to test caiasoft retrieving jobs
* [MODRS-48](https://issues.folio.org/browse/MODRS-48) - Configuration fields enhancement

### Bug fixes
* [MODRS-93](https://issues.folio.org/browse/MODRS-93) - Issues related to optimistic locking while PUT executed for inventory/items/ endpoint
* [MODRS-91](https://issues.folio.org/browse/MODRS-91) - Kiwi - Item status becomes ‘In Transit’ when item returns to the remote storage
* [MODRS-84](https://issues.folio.org/browse/MODRS-84) - Cannot mark item retrieved if there are more than 1 in retrieval queue
* [MODRS-81](https://issues.folio.org/browse/MODRS-81) - Tenant deletion API does not purge database schema
* [MODRS-72](https://issues.folio.org/browse/MODRS-72) - Improve logging: Accession flow for Dematic doesn't work

## 1.2.0 Released
The primary focus of this release was to fix bugs

[Full Changelog](https://github.com/folio-org/mod-remote-storage/compare/v1.1.0...v1.2.0)

### Bug fixes
* [MODRS-68](https://issues.folio.org/browse/MODRS-68) - Accession queue records created as already accessioned

## 1.1.0 Released
The primary focus of this release was to implement business logic for CaiaSoft

[Full Changelog](https://github.com/folio-org/mod-remote-storage/compare/v1.0.3...v1.1.0)

### Technical tasks
* [MODRS-41](https://issues.folio.org/browse/MODRS-41) - Update postgresql to 42.2.18 or spring-boot-starter-parent to 2.3.5.RELEASE

### Stories
* [MODRS-67](https://issues.folio.org/browse/MODRS-67) - Improvements for querying mechanism for MappingsController and ExtendedMappingsController
* [MODRS-66](https://issues.folio.org/browse/MODRS-66) - Implement querying mechanism for MappingsController and ExtendedMappingsController
* [MODRS-58](https://issues.folio.org/browse/MODRS-58) - Update circulation interface dependency to support v11
* [MODRS-54](https://issues.folio.org/browse/MODRS-54) - Extend RS configuration to support accession workflow for CaiaSoft
* [MODRS-52](https://issues.folio.org/browse/MODRS-52) - Accession Flow (Cornell)
* [MODRS-51](https://issues.folio.org/browse/MODRS-51) - Accession Flow (Duke)
* [MODRS-50](https://issues.folio.org/browse/MODRS-50) - CaiaSoft Accession Table
* [MODRS-47](https://issues.folio.org/browse/MODRS-47) - Accession Queue Record updating for CaiaSoft Integration
* [MODRS-45](https://issues.folio.org/browse/MODRS-45) - Remove accession workflow preference from Configuration
* [MODRS-43](https://issues.folio.org/browse/MODRS-43) - Caiasoft: Returning an Item to remote storage (Cornell flow)
* [MODRS-39](https://issues.folio.org/browse/MODRS-39) - Caiasoft: Returning an Item to remote storage (Duke flow)
* [MODRS-38](https://issues.folio.org/browse/MODRS-38) - Caiasoft: Requesting a Remote Storage Item for Circulation
* [MODRS-37](https://issues.folio.org/browse/MODRS-37) - CaiaSoft: Accession Flow
* [MODRS-36](https://issues.folio.org/browse/MODRS-36) - Mark fields as required
* [MODRS-31](https://issues.folio.org/browse/MODRS-31) - Standard health check endpoint
* [MODRS-28](https://issues.folio.org/browse/MODRS-28) - Make sample data consistent
* [MODRS-24](https://issues.folio.org/browse/MODRS-24) - Extend RS configuration to support accession/return workflows for CaiaSoft
* [MODRS-23](https://issues.folio.org/browse/MODRS-23) - Add CaiaSoft Provider to providers list

### Bug fixes
* [MODRS-56](https://issues.folio.org/browse/MODRS-56) - Accession flow (Dematic) doesn't work
* [MODRS-32](https://issues.folio.org/browse/MODRS-32) - Update circulation interface version to 10.0

## 1.0.3 Released
The focus of this release was to fix issues related to the cache

[Full Changelog](https://github.com/folio-org/mod-remote-storage/compare/v1.0.2...v1.0.3)

### Bug Fixes
* [MODRS-42](https://issues.folio.org/browse/MODRS-42) - Unable to view configuration edits in third pane

## 1.0.2 Released
The focus of this release was to create health-check and update circulation interface version

[Full Changelog](https://github.com/folio-org/mod-remote-storage/compare/v1.0.1...v1.0.2)

### Bug Fixes
* [MODRS-31](https://issues.folio.org/browse/MODRS-31) - Standard health check endpoint

## 1.0.1 Released
The focus of this release was to fix deployment issue

[Full Changelog](https://github.com/folio-org/mod-remote-storage/compare/v1.0.0...v1.0.1)

### Bug Fixes
* [MODRS-30](https://issues.folio.org/browse/MODRS-30) - mod-remote-storage building failure due to unit test

## 1.0.0 Released
The primary focus of this release was to implement Remote Storage logic

### Stories
* [MODRS-18](https://issues.folio.org/browse/MODRS-18) Tech Debt: caching for remote storage services
* [MODRS-17](https://issues.folio.org/browse/MODRS-17) Configurations: add credential properties supporting
* [MODRS-15](https://issues.folio.org/browse/MODRS-15) API for list of providers
* [MODRS-11](https://issues.folio.org/browse/MODRS-11) Method for check-in item in primary Service Point
* [MODRS-10](https://issues.folio.org/browse/MODRS-10) Handling item return notification
* [MODRS-6](https://issues.folio.org/browse/MODRS-6) Requesting (Retrieval) a Remote Storage Item
* [MODRS-5](https://issues.folio.org/browse/MODRS-5) API for edge modules
* [MODRS-4](https://issues.folio.org/browse/MODRS-4) FOLIO-initiated sending items to the accession queue
* [MODRS-3](https://issues.folio.org/browse/MODRS-3) Remote storages configuration in FOLIO
* [MODRS-2](https://issues.folio.org/browse/MODRS-2) Work with remote storage locations
* [MODRS-1](https://issues.folio.org/browse/MODRS-1) Project Setup: mod-remote-storage

### Bug Fixes
* [MODRS-21](https://issues.folio.org/browse/MODRS-21) - mod-remote-storage tenant initialization fails with 500 error
* [MODRS-20](https://issues.folio.org/browse/MODRS-20) - Accessions API doesn't work with compound query
* [MODRS-16](https://issues.folio.org/browse/MODRS-16) - Remote storage backend requests do not work
