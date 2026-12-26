using System;
using Contracts;

static class Program
{
    static void Main()
    {
        var person = new Local.DefinedTypes.EuXRoadTest.Person { Name = "Mari" };
        var greeting = new Inline.DefinedTypes.EuXRoadTest.Greeting { Text = $"Hello, {person.Name}!" };

        if (greeting.Text != "Hello, Mari!")
            throw new InvalidOperationException($"Unexpected greeting: {greeting.Text}");

        Console.WriteLine(greeting.Text);
    }
}
