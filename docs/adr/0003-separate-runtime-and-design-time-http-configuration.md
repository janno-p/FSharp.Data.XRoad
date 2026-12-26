---
status: accepted
---

# Separate runtime and design-time HTTP configuration

Applications can supply an `HttpClient` at runtime, but the F# compiler runs the provider before the application starts.
Require a caller-owned `HttpClient` for runtime service calls. The provider owns its design-time HTTP clients.

## Consequences

The application controls runtime authentication, certificate trust, timeouts and client lifetime.
The library leaves the supplied client settings unchanged and never disposes the client.
Generated service ports use an explicit endpoint URI or the full `HttpClient.BaseAddress`.
They expose the WSDL address as `DefaultAddress` so callers can select it explicitly.
The same rules apply to runtime `GetWsdlAsync` calls.

Applications register a [`DelegatingHandler` for message inspection](../http-message-inspection.md) when they create the client.
This replaces `RequestReady` and `ResponseReady`. The runtime supplies the X-Road context and supports repeatable copies of headers and content.
The application controls whether inspection runs once per service call or once per retry attempt.

At design time, use platform certificate validation by default.
Allow an explicit SHA-256 fingerprint for a self-signed certificate at a specific HTTPS host and port.
Keep hostname and validity checks. Other hosts and runtime service calls do not inherit this trust.

## Schema downloads and caching

An XML namespace identifies a set of names. The provider never uses it as a download address.
If an import omits `schemaLocation`, resolve it from available schemas. If the namespace is unavailable, report the unresolved import.

Resolve relative paths in local or remote documents against the document that contains the reference.
For inline WSDL, use the compiler’s resolution folder.
For a WSDL attachment from a meta service, require `SchemaBaseUri` when a relative reference needs a base.

Local and inline service descriptions stay offline by default. Remote descriptions can load schemas from their own origin.
`AllowedSchemaOrigins` lists additional origins, separated by commas. Each origin specifies a scheme, host and effective port.
Apply these rules to every redirect and nested schema import. `SchemaBaseUri` determines the location and grants no additional access.

Keep remote discovery results and service descriptions in a bounded memory cache for each provider instance.
Separate entries by trust configuration so that a stricter request cannot reuse data from a more permissive one.
Release the cache when the provider is disposed.

`ForceRefresh` defaults to `false` on providers that retrieve remote documents.
When `true`, each new generation request bypasses cached remote documents, including imported schemas.
Reuse each download within that request. The flag takes effect when the compiler invokes the provider.
