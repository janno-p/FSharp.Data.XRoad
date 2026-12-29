// The test supplies the discovery URI at compile time and the runtime URI as an argument.
open FSharp.Data.XRoad
open System
open System.Net.Http
open System.Threading
open System.Threading.Tasks

type Server = LoadXRoadInstance<"urn:discovery", "SUBSYSTEM:EE/GOV/123/client">
type Agency = Server.Producers.GOV.``Agency (456)``
type MemberLookup = Agency.Services.lookup
type RegistryLookup = Agency.Subsystems.registry.Services.``lookup/v1``

let run () =
    use http = new HttpClient()
    http.DefaultRequestHeaders.Add("X-Test-Client", "runtime")
    let result (call: Task<string>) = call.GetAwaiter().GetResult()
    try
        RegistryLookup.GetWsdlAsync(http) |> result |> ignore
        failwith "Expected a missing runtime destination."
    with :? InvalidOperationException as error when error.Message.Contains("BaseAddress") -> ()

    http.BaseAddress <- Uri(fsi.CommandLineArgs[1])
    let destination = Uri(http.BaseAddress, "/other/xroad?tenant=test")
    let check call =
        let actual = result call
        if actual <> "<definitions name='Tõnu'/>" then failwith $"Unexpected WSDL: {actual}"
    MemberLookup.GetWsdlAsync(http) |> check
    RegistryLookup.GetWsdlAsync(http, CancellationToken.None) |> check
    RegistryLookup.GetWsdlAsync(http, destination) |> check
    MemberLookup.GetWsdlAsync(http, destination, CancellationToken.None) |> check

    let cancelled = CancellationToken(true)
    for call in [ MemberLookup.GetWsdlAsync(http, cancellationToken = cancelled)
                  RegistryLookup.GetWsdlAsync(http, destination, cancelled) ] do
        try
            result call |> ignore
            failwith "Expected cancellation."
        with :? OperationCanceledException when call.IsCanceled -> ()

run ()
