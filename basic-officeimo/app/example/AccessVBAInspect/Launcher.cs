using OfficeIMO;
using OfficeIMO.Access;
using OfficeIMO.Core;

using System.CommandLine;
using System.CommandLine.Parsing;
using System.Linq;
using System.Collections.Generic;
using System.Reflection;
using System;
using System.IO;
using System.IO.Packaging;

namespace AccessVBAInspect {
  public enum ExtractionTarget {
    Modules,
    Forms,
    Queries,
    References
  }

	public class Launcher {

		private static ExtractionTarget[] targets = (ExtractionTarget[])Enum.GetValues(typeof(ExtractionTarget));
		private static Dictionary<string, List<string>> results = new Dictionary<string, List<string>> {};
		private static List<string> logs = new List<string>();

		private static readonly string name = Assembly.GetExecutingAssembly().GetName().Name;

		public static void Main(string[] args) {
			// https://learn.microsoft.com/en-us/dotnet/api/system.io.fileinfo?view=netframework-4.8
			Argument <FileInfo[]>filesArgument = new("files") {
				Arity = ArgumentArity.OneOrMore,
				Description = "files to examine"
			};
      // https://learn.microsoft.com/en-us/dotnet/api/system.commandline.option-1?view=net-11.0-pp&viewFallbackFrom=netframework-4.8
			IEnumerable<string>targets = Enum.GetValues(typeof(ExtractionTarget)).Cast<ExtractionTarget>().Select(element => element.ToString());

			Option <ExtractionTarget[]>extractOption = new ("--extract") {
				Arity = ArgumentArity.ZeroOrMore,
				Description = "Content to extract. Specify additional content by repetition. Accepted values: " + String.Join(",", targets.ToArray())
			};
      // https://learn.microsoft.com/en-us/dotnet/api/system.commandline.rootcommand?view=net-11.0-pp&viewFallbackFrom=netframework-4.8
			RootCommand rootCommand = new ("Examine Access file. Extract Modules, Queries, References, Forms");
			rootCommand.Arguments.Add(filesArgument);
			rootCommand.Options.Add(extractOption);
			// https://learn.microsoft.com/en-us/dotnet/api/system.commandline.command.setaction?view=net-11.0-pp&viewFallbackFrom=netframework-4.8
      // https://learn.microsoft.com/en-us/dotnet/api/system.commandline.parseresult?view=net-11.0-pp&viewFallbackFrom=netframework-4.8
			rootCommand.SetAction((ParseResult parseResult) => Program.InspectFiles(parseResult.GetValue(filesArgument)!, parseResult.GetValue(extractOption) ?? new[] { ExtractionTarget.Modules }));
      logs.Add(String.Format("Status: {0}", ((rootCommand.Parse(args).Invoke()) == 0 ? "Success":"Error")));

			Logger.writeResults(Program.Results, targets.Select(element => element.ToString()).ToList().ToArray());
			Logger.writeProcessLogs(logs);
      return;
    }
	}
}
