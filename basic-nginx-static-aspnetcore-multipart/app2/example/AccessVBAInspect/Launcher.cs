using System.CommandLine;
using System.CommandLine.Parsing;
using System.Linq;
using System.Collections.Generic;
using System.Reflection;
using System.IO;
using System;

namespace AccessVBAInspect
{

    public class Launcher
    {
        private static List<string> logs = new List<string>();

        private static readonly string name = Assembly.GetExecutingAssembly().GetName().Name;
        public static void Main(string[] args)
        {
            // https://learn.microsoft.com/en-us/dotnet/api/system.io.fileinfo?view=netframework-4.8
            Argument<FileInfo[]> filesArgument = new("files")
            {
                Arity = ArgumentArity.OneOrMore,
                Description = "files to examine"
            };
            // https://learn.microsoft.com/en-us/dotnet/api/system.commandline.option-1?view=net-11.0-pp&viewFallbackFrom=netframework-4.8
            IEnumerable<string> targets = Enum.GetValues(typeof(Program.ExtractionTarget)).Cast<Program.ExtractionTarget>().Select(element => element.ToString());

            Option<Program.ExtractionTarget[]> extractOption = new("--extract")
            {
                Arity = ArgumentArity.ZeroOrMore,
                Description = "Content to extract. Specify additional content by repetition. Accepted values: " + String.Join(",", targets.ToArray())
            };
            // https://learn.microsoft.com/en-us/dotnet/api/system.commandline.rootcommand?view=net-11.0-pp&viewFallbackFrom=netframework-4.8
            RootCommand rootCommand = new("Examine Access file. Extract Modules, Queries, References, Forms");
            rootCommand.Arguments.Add(filesArgument);
            rootCommand.Options.Add(extractOption);
            Program program = new Program();
            logs = program.Logs;
            // https://learn.microsoft.com/en-us/dotnet/api/system.commandline.command.setaction?view=net-11.0-pp&viewFallbackFrom=netframework-4.8
            // https://learn.microsoft.com/en-us/dotnet/api/system.commandline.parseresult?view=net-11.0-pp&viewFallbackFrom=netframework-4.8
            rootCommand.SetAction((ParseResult parseResult) => program.InspectFiles(parseResult.GetValue(filesArgument)!, parseResult.GetValue(extractOption) ?? new Program.ExtractionTarget[] { }));
            logs.Add(String.Format("{0} status: {1}", name, ((rootCommand.Parse(args).Invoke()) == 0 ? "Success" : "Error")));

            Logger.writeProcessLogs(program.Logs);
            Logger.writeResults(program.Results, targets.Select(element => element.ToString()).ToList().ToArray());
            return;
        }
    }
}
