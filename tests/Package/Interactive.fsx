open System
open FSharp.Data.XRoad

type Registry = GenerateTypesUsingServiceDescription<"Contracts/Person.wsdl", ForceRefresh = true>

let greeting = Registry.DefinedTypes.EuXRoadTest.Greeting(Text = "Hello, Mari!")
GC.Collect()
GC.WaitForPendingFinalizers()
GC.Collect()

if greeting.Text <> "Hello, Mari!" then
    failwith $"The generated greeting changed after garbage collection: {greeting.Text}"
