using System;
using System.Net.Http;
using System.Text;
using System.Threading;
using System.Threading.Tasks;
using Contracts;
using FSharp.Data.XRoad;

static class Program
{
    const string Description = "<definitions xmlns='http://schemas.xmlsoap.org/wsdl/' targetNamespace='urn:registry'/>";

    sealed class SecurityServer : HttpMessageHandler
    {
        protected override Task<HttpResponseMessage> SendAsync(HttpRequestMessage request, CancellationToken cancellationToken)
        {
            var envelope = new StringContent(
                "<s:Envelope xmlns:s='http://schemas.xmlsoap.org/soap/envelope/' xmlns:x='http://x-road.eu/xsd/xroad.xsd'>" +
                "<s:Body><x:getWsdlResponse><x:serviceCode>lookup</x:serviceCode></x:getWsdlResponse></s:Body></s:Envelope>",
                Encoding.UTF8, "text/xml");
            var attachment = new StringContent(Description, Encoding.UTF8, "application/wsdl+xml");
            attachment.Headers.Add("Content-ID", "<description>");
            return Task.FromResult(new HttpResponseMessage { Content = new MultipartContent("related") { envelope, attachment } });
        }
    }

    static async Task Main()
    {
        var person = new Local.DefinedTypes.EuXRoadTest.Person { Name = "Mari" };
        var greeting = new Inline.DefinedTypes.EuXRoadTest.Greeting { Text = $"Hello, {person.Name}!" };

        if (greeting.Text != "Hello, Mari!")
            throw new InvalidOperationException($"Unexpected greeting: {greeting.Text}");

        Console.WriteLine(greeting.Text);

        var client = new XRoadMemberIdentifier("EE", "GOV", "123", "client");
        var service = new XRoadServiceIdentifier(new XRoadMemberIdentifier("EE", "GOV", "456", "registry"), "lookup");
        using (var http = new HttpClient(new SecurityServer()) { BaseAddress = new Uri("https://server.example/xroad") })
        {
            var first = await service.GetWsdlAsync(http, client);
            var second = await service.GetWsdlAsync(http, client, new Uri("https://other.example/xroad"), CancellationToken.None);
            if (first != Description || second != Description)
                throw new InvalidOperationException("Unexpected service description.");
        }
    }
}
