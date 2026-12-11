using System;
using System.Collections.Generic;

namespace Demo
{
    /// <summary>Entry point.</summary>
    public static class Program
    {
        private const int Count = 3;

        public static async Task Main(string[] args)
        {
            var items = new List<string> { "a", "b" };
            foreach (var item in items)
                Console.WriteLine($"Item: {item} #{Count}");
            int? maybe = null;
            await Task.Delay(10);
            char c = '\n'; double d = 1.5e3;
        }
    }
}
