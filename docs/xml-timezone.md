# UTC offsets in XML Schema dates and times

An offset measures the difference between local time and UTC.
XML Schema (XSD) [1.0 (second edition)][xsd10] and 1.1 allow [`xs:date`][date11], [`xs:time`][time11], and [`xs:dateTime`][xsd11] to omit the offset.
Neither edition assumes UTC or the host computer’s time zone when the offset is missing.

For example, `2026-01-01` has no offset. Adding `Z` changes its value.
`2026-01-01Z`, `2026-01-01+00:00`, and `2026-01-01-00:00` all specify the [same zero offset][zero].
Both editions use `Z` as the canonical spelling for zero.

## X-Road service calls

The [X-Road message protocol, section 3.2][xroad] uses XML Schema for operation parameters.
The [header][headers] and [body][body] rules specify no default time zone.
Only a service contract or an explicit application rule can supply the missing information.
For example, a birth date can stand alone. An appointment at `2026-07-01T09:00:00` needs more information to identify a specific instant.

An XML schema can require an offset. For example, XSD 1.1 requires one for [`xs:dateTimeStamp`][timestamp].
An absent offset then makes the value invalid.

## What the existing serializer does

The [endpoint][endpoint] reads the host’s UTC offset at construction.
The [response reader][reader] passes this offset to the [date and time parsers][parse].
They apply it to any value without an offset. The [writer][write] then emits the added offset.

I ran the [test helpers][helpers] against the .NET 11 runtime with a new endpoint in each process.
The endpoint in Tallinn started in winter. The table shows the same XML values after deserialization and serialization.

| Input | Host set to `UTC` | Host set to `Europe/Tallinn` |
| --- | --- | --- |
| `2026-07-01` | `2026-07-01Z` | `2026-07-01+02:00` |
| `09:00:00` | `09:00:00Z` | `09:00:00+02:00` |
| `2026-07-01T09:00:00` | `2026-07-01T09:00:00Z` | `2026-07-01T09:00:00+02:00` |
| `2026-07-01T09:00:00+03:00` | `2026-07-01T09:00:00+03:00` | `2026-07-01T09:00:00+03:00` |

Even if a service specifies Tallinn time, the winter offset gives the wrong result for July.
For `Europe/Tallinn`, [`TimeZoneInfo.GetUtcOffset`][get-offset] returned `+02:00` on January 1 and `+03:00` on July 1, 2026.
The [decision for the next release](adr/0002-preserve-xml-temporal-values.md) removes `DefaultOffset` and preserves the missing offset.

## Converting to .NET values

For an `xs:dateTime` that fits the range and precision of `DateTime`, [`DateTimeKind.Unspecified`][kind] preserves the lack of an offset.
The [one-argument `DateTimeOffset` constructor][ctor] assigns the host’s offset to such a `DateTime`.
Use an explicit offset when the service contract supplies one.
If the contract names a time zone, account for [skipped][skipped] and [repeated][repeated] times during clock changes.

## Comparison and canonical formatting

[XSD 1.1 distinguishes equality from identity][identity]. For example, `09:00:00+03:00` and `06:00:00Z` on the same date identify the same instant.
The [runtime design](adr/0002-preserve-xml-temporal-values.md#equality) uses identity for .NET equality so that callers can detect a change in the offset.

When both `xs:dateTime` values omit the offset, XSD compares their date and time fields directly.
When only one omits it, the values are unequal.
[XSD 1.0][order10] and [XSD 1.1][order11] test `+14:00` and `-14:00` for the missing offset.
If the same value comes first in both tests, XSD can order the pair.
Otherwise, the values are [incomparable][order].

In canonical form, XSD 1.0 converts [`xs:dateTime`][datetime] and [`xs:time`][time] with offsets to UTC.
For [`xs:date`][date], it can shift the date and offset together: `2002-10-10+13:00` becomes `2002-10-09-11:00`.
[XSD 1.1][canonical] keeps each nonzero offset. Both editions leave missing offsets absent.

When an offset is missing, [XPath and XQuery 3.1][comparison] use an [implicit time zone][implicit] from the evaluation context for comparisons.
The comparison leaves the original value unchanged.

[xsd10]: https://www.w3.org/TR/2004/REC-xmlschema-2-20041028/#dateTime
[date11]: https://www.w3.org/TR/2012/REC-xmlschema11-2-20120405/#vp-dateLexRep
[time11]: https://www.w3.org/TR/2012/REC-xmlschema11-2-20120405/#vp-timeLexRep
[xsd11]: https://www.w3.org/TR/2012/REC-xmlschema11-2-20120405/#vp-dateTimeLexRep
[identity]: https://www.w3.org/TR/2012/REC-xmlschema11-2-20120405/#dateTime
[xroad]: https://docs.x-road.global/Protocols/pr-mess_x-road_message_protocol.html#32-describing-services-with-wsdl
[headers]: https://docs.x-road.global/Protocols/pr-mess_x-road_message_protocol.html#22-message-headers
[body]: https://docs.x-road.global/Protocols/pr-mess_x-road_message_protocol.html#23-message-body
[timestamp]: https://www.w3.org/TR/2012/REC-xmlschema11-2-20120405/#dateTimeStamp
[endpoint]: ../src/FSharp.Data.XRoad/FSharp.Data.XRoad.fs#L307-L315
[reader]: ../src/FSharp.Data.XRoad/FSharp.Data.XRoad.Protocol.fs#L62-L69
[parse]: ../src/FSharp.Data.XRoad/FSharp.Data.XRoad.Emit.fs#L1558-L1580
[write]: ../src/FSharp.Data.XRoad/FSharp.Data.XRoad.Emit.fs#L1521-L1532
[helpers]: ../tests/FSharp.Data.XRoad.Tests/FSharp.Data.XRoad.Helpers.fs#L28-L51
[get-offset]: https://learn.microsoft.com/en-us/dotnet/api/system.timezoneinfo.getutcoffset
[kind]: https://learn.microsoft.com/en-us/dotnet/api/system.datetimekind
[ctor]: https://learn.microsoft.com/en-us/dotnet/api/system.datetimeoffset.-ctor#system-datetimeoffset-ctor(system-datetime)
[skipped]: https://learn.microsoft.com/en-us/dotnet/api/system.timezoneinfo.isinvalidtime
[repeated]: https://learn.microsoft.com/en-us/dotnet/api/system.timezoneinfo.isambiguoustime
[zero]: https://www.w3.org/TR/2004/REC-xmlschema-2-20041028/#dateTime-timezones
[order10]: https://www.w3.org/TR/2004/REC-xmlschema-2-20041028/#dateTime-order
[order11]: https://www.w3.org/TR/2012/REC-xmlschema11-2-20120405/#theSevenPropertyModel
[order]: https://www.w3.org/TR/2012/REC-xmlschema11-2-20120405/#order
[datetime]: https://www.w3.org/TR/2004/REC-xmlschema-2-20041028/#dateTime-canonical-representation
[time]: https://www.w3.org/TR/2004/REC-xmlschema-2-20041028/#time-canonical-repr
[date]: https://www.w3.org/TR/2004/REC-xmlschema-2-20041028/#recoverable-timezone
[canonical]: https://www.w3.org/TR/2012/REC-xmlschema11-2-20120405/#f-tzCanFragMap
[comparison]: https://www.w3.org/TR/2017/REC-xpath-functions-31-20170321/#comp.datetime
[implicit]: https://www.w3.org/TR/2017/REC-xpath-31-20170321/#dt-timezone
