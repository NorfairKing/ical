// Implements the [ref:EchoProtocol].
using System;
using System.Collections.Generic;
using System.IO;
using System.Text;
using Ical.Net;
using Ical.Net.Serialization;

static class Echo
{
    static string Respond(string request)
    {
        try
        {
            var calendar = Calendar.Load(request);
            if (calendar == null)
            {
                return "Eexpected one calendar, got none";
            }
            return "O" + new CalendarSerializer().SerializeToString(calendar);
        }
        catch (Exception e)
        {
            return "E" + e.GetType().FullName + ": " + e.Message;
        }
    }

    static void Main()
    {
        var utf8 = new UTF8Encoding(false);
        using var stdin = Console.OpenStandardInput();
        using var stdout = Console.OpenStandardOutput();
        var request = new List<byte>();
        int b;
        while ((b = stdin.ReadByte()) != -1)
        {
            if (b != 0)
            {
                request.Add((byte)b);
                continue;
            }
            var response = utf8.GetBytes(Respond(utf8.GetString(request.ToArray())));
            stdout.Write(response, 0, response.Length);
            stdout.WriteByte(0);
            stdout.Flush();
            request.Clear();
        }
    }
}
