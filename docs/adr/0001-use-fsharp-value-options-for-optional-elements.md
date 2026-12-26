---
status: accepted
---

# Use F# value options for optional elements

An element can be both optional and nillable, so callers must distinguish omission, nil and a supplied value.
Use `'T voption` from `FSharp.Core` for optional elements and represent nillability separately.
This removes the `Optional` dependency and lets C# applications use implicit conversions when they reference an F# assembly with generated types.

## Consequences

An optional, nillable integer has type `Nullable<int> voption` in F# and `FSharpValueOption<int?>` in C#.
C# callers can assign `default` to omit the element, `null` to send nil or `0` to send zero.
Test all three cases in F# and C# through generated request objects and any optional scalar parameters.
