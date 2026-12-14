# Changelog

All notable changes to `autotouch` will be documented in this file.

## 0.1.0 - 2026-12-14

### Added

- Initial OCaml SDK for the Autotouch AI REST API (`https://app.autotouch.ai/api`).
- RFC 8259 JSON parser and serializer (`Autotouch.Json`) compatible with `Yojson.Basic.t` polymorphic variants.
- Pluggable HTTP transport interface (`Autotouch.Transport`) with a built-in `curl` transport and pure mock support for offline testing.
- Typed client methods for auth checks, leads CRUD, scalar-only lead updates, lead contact channels, lead queries, canonical lead bulk deletes, companies CRUD, company updates omitting `domain`, company queries, and canonical company bulk deletes.
- Structured error helpers (`Autotouch.Error`) with status predicates and message extraction.
