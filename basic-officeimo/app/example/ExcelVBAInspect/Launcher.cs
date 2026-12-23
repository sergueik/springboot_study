using ExcelVBAInspect;
using System;
using System.Collections.Generic;
using System.CommandLine;
using System.CommandLine.Parsing;
using System.IO;
using System.Linq;
using System.Reflection;
using static ExcelVBAInspect.Program;

namespace ExcelVBAInspect {

    public class Launcher   {
        private static List<string> logs = new List<string>();
        private static readonly string name = Assembly.GetExecutingAssembly().GetName().Name;
        public static void Main(string[] args ){

            // https://learn.microsoft.com/en-us/dotnet/api/system.io.fileinfo

            Argument<FileInfo[]> filesArgument = new Argument<FileInfo[]>("files") {
                Arity = ArgumentArity.OneOrMore,
                Description = "Excel files to examine"
            };

            // https://learn.microsoft.com/en-us/dotnet/api/system.commandline.option-1?view=net-11.0-pp&viewFallbackFrom=netframework-4.8
            IEnumerable<string> targets = Enum.GetValues(typeof(Program.ExtractionTarget)).Cast<Program.ExtractionTarget>().Select(element => element.ToString());
            Option<Program.ExtractionTarget[]> extractOption =
              new Option<Program.ExtractionTarget[]>("--extract") {
                  Arity = ArgumentArity.ZeroOrMore,
                  Description =
                  "Content to extract. Accepted values: " +
                  String.Join(",", targets.Select(element => element.ToString()).ToArray())
              };

            RootCommand rootCommand = new RootCommand("Examine Excel files");

            rootCommand.Arguments.Add(filesArgument);
            rootCommand.Options.Add(extractOption);
            Program program = new Program();
            logs = program.Logs;

            rootCommand.SetAction((ParseResult parseResult) => {

                FileInfo[] files = parseResult.GetValue(filesArgument);

                Program.ExtractionTarget[] selectedTargets = parseResult.GetValue(extractOption);

                if (selectedTargets == null || selectedTargets.Length == 0) {
                    selectedTargets = new Program.ExtractionTarget[] { Program.ExtractionTarget.Modules };
                }

                return program.InspectFiles(files, selectedTargets);
            });

            logs.Add(String.Format("{0} status: {1}", name, ((rootCommand.Parse(args).Invoke()) == 0 ? "Success" : "Error")));

            Logger.writeProcessLogs(program.Logs);
            Logger.writeResults(program.Results, targets.Select(element => element.ToString()).ToList().ToArray());
        }
    }
}
