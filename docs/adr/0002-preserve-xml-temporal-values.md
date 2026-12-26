---
status: accepted
---

# Preserve XML dates, times and durations

The built-in .NET types on our supported targets cannot represent all the distinctions that XML Schema makes.
Use immutable `XsdDate`, `XsdTime`, `XsdDateTime` and `XsdDuration` types in the X-Road runtime library.
This removes the NodaTime dependency and gives the library responsibility for parsing, validation and formatting.

## Offsets and conversions

Follow XML Schema 1.1 and [document the implementation limits](https://www.w3.org/TR/2012/REC-xmlschema11-2-20120405/#partial-implementation).
Use `Int32` for years, including negative years, year zero and expanded years such as `12004`.
Report values outside the supported range separately from malformed XML.

Support nanosecond precision for times, date-times and durations. Ignore trailing zeros when counting fractional digits.
Accept `.1234567890` because it equals `.123456789`. Reject `.1234567891` because the conversion loses precision.

Accept offsets in whole minutes from `-14:00` through `+14:00`.
Represent the offset as `TimeSpan?`. Use `null` for an [absent offset](../xml-timezone.md) and `TimeSpan.Zero` for explicit UTC.

Remove `DefaultOffset` from the endpoint. Only the application can decide which time zone applies when the service omits the offset.
For example, `2026-01-01` must remain distinct from `2026-01-01Z` after a round trip.

`XsdDateTime.TryToDateTime` returns a `DateTime` with `Kind = Unspecified` for a value without an offset.
`XsdDateTime.TryToDateTimeOffset` requires an explicit offset.
Both conversions return `false` if the destination cannot preserve the value exactly.

## Equality

Use the date and time fields and the offset for .NET equality and hashing.
For example, `2026-07-01T09:00:00+03:00` and `2026-07-01T06:00:00Z` represent the same instant but retain different offsets.
They are distinct keys in a .NET dictionary. Provide a separate comparison for instants.
Treat `Z`, `+00:00` and `-00:00` as the same zero offset.

## Durations

Keep calendar units in durations. One month (`P1M`) can differ from 30 days (`P30D`).
Use `Int64` for the whole-number components and one sign for the entire duration.
Convert a duration to `TimeSpan` only when it has no years or months and fits the range and precision of `TimeSpan`.
