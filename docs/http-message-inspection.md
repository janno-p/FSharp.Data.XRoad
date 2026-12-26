# Inspect an X-Road service call with HttpClient

This example describes the [planned runtime API](adr/0003-separate-runtime-and-design-time-http-configuration.md).
The current package still uses `RequestReady` and `ResponseReady`.
The example assumes that an F# project generates a service port named `Registry.PersonPort` for a C# application.

## Register the handler

Register the handler when you create the `HttpClient`. Reuse the client across service calls.
The application owns the client and disposes it at shutdown.

```csharp
var handler = new InspectXRoadHandler(
    new HttpClientHandler(),
    (messageId, direction, copy) =>
        Console.WriteLine($"{messageId} {direction}: {copy.Length} bytes"));

var client = new HttpClient(handler)
{
    BaseAddress = new Uri("https://security.example.org/xroad")
};
var port = new Registry.PersonPort(client);
```

The callback receives a copy of the HTTP headers and body. For multipart messages, the body includes the SOAP envelope and binary attachments.
The example prints only the message ID, direction and byte count.
Use test data for full message capture. Headers and bodies can contain credentials and personal data.

## Inspect both messages

The runtime attaches the X-Road header, effective message ID, service code and service version to each request.
`TryGetXRoadContext` reads this information without adding HTTP headers.
The handler forwards other requests without inspection.

```csharp
using System;
using System.IO;
using System.Net.Http;
using System.Threading;
using System.Threading.Tasks;
using FSharp.Data.XRoad;

public sealed class InspectXRoadHandler : DelegatingHandler
{
    private readonly Action<string, string, Stream> inspect;

    public InspectXRoadHandler(
        HttpMessageHandler inner, Action<string, string, Stream> inspect)
        : base(inner) => this.inspect = inspect;

    protected override async Task<HttpResponseMessage> SendAsync(
        HttpRequestMessage request, CancellationToken cancellationToken)
    {
        if (!request.TryGetXRoadContext(out var call))
            return await base.SendAsync(request, cancellationToken).ConfigureAwait(false);

        using (var copy = new MemoryStream())
        {
            await request.SaveXRoadMessageAsync(copy).ConfigureAwait(false);
            copy.Position = 0;
            inspect(call.MessageId, "request", copy);
        }

        var response = await base.SendAsync(request, cancellationToken).ConfigureAwait(false);
        try
        {
            using (var copy = new MemoryStream())
            {
                await response.SaveXRoadMessageAsync(copy).ConfigureAwait(false);
                copy.Position = 0;
                inspect(call.MessageId, "response", copy);
            }
            return response;
        }
        catch
        {
            response.Dispose();
            throw;
        }
    }
}
```

Read each copy during the callback. The handler disposes the copy when the callback returns.
`SaveXRoadMessageAsync` leaves the original content readable, even for an HTTP 500 response with a SOAP fault.
Each copy needs memory for the entire message.

If the request callback throws, the handler stops before transmission.
If the response callback throws, the server can already have completed the operation. Retrying the call can repeat its effects.
If the application configures retries, place this handler outside the retry handler to inspect one request and the final response.
