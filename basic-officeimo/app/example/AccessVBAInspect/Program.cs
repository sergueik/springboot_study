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

	public class Program {

    private static ExtractionTarget[] targets = (ExtractionTarget[])Enum.GetValues(typeof(ExtractionTarget));
    private static Dictionary<string, List<string>> results = new Dictionary<string, List<string>> {};
    private static List<string> logs = new List<string>();

		private static readonly string name = Assembly.GetExecutingAssembly().GetName().Name;
		public static int InspectFiles(FileInfo[] files, ExtractionTarget[] targets) {
			Console.Error.WriteLine(String.Format(@"{0} Exctacting: {1}", name, String.Join(",", targets.Select(element => element.ToString()).ToList().ToArray())));
			var exitCode = 0;
			foreach(FileInfo file in files) {
				try {
					using (AccessDocument source = AccessDocument.Load(file.FullName, new AccessLoadOptions { AccessMode = DocumentAccessMode.ReadOnly })) {
						if (source is null){
							logs.Add(String.Format("Source file {0} not read", file.FullName));
							exitCode = 1;
							continue;
						}
						InspectDocument(source, targets);
					}
				} catch (InvalidDataException e) {
					throw new InvalidOperationException( "Failed to inspect Access document.", e);
				}
			}
			return exitCode;
		}

		public static int InspectDocument(AccessDocument source, ExtractionTarget[] targets) {
			foreach (ExtractionTarget target in targets ) {
				results.Add(target.ToString(), new List<string>());
			}

      if ( targets.Contains(ExtractionTarget.Modules)) {
        if (source.VbaProject != null && source.VbaProject.Modules.Count > 0) 
          foreach (AccessVbaModuleInfo module in source.VbaProject.Modules)
            results["Modules"].Add(module.Source ?? module.SourceLimitation);
      }
      if ( targets.Contains(ExtractionTarget.Forms)) {
        
        if (source.Forms.Count != 0) {        
          foreach (AccessApplicationObject form in source.Forms) {
            results["Forms"].Add($"{form.Name}: {form.Definition?.RecordSource}");
            foreach (AccessStorageStream stream in form.Streams)
              results["Forms"].Add($"{stream.Path}: {stream.Payload.GetBytes().Length} bytes");
          }
        }
      }
      if ( targets.Contains(ExtractionTarget.Queries)) {
        if (source.Queries.Count != 0 ) 
          foreach (AccessQueryDefinition queryDefinition in source.Queries)
            results["Queries"].Add(String.Format("Query: {0}\n{1}", queryDefinition.Name, ((queryDefinition.HasSql)? queryDefinition.Sql : "SQL unavailable")));
      }
      return 0;
		}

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
			rootCommand.SetAction((ParseResult parseResult) => InspectFiles(parseResult.GetValue(filesArgument)!, parseResult.GetValue(extractOption) ?? new[] { ExtractionTarget.Modules }));
      logs.Add(String.Format("Status: {0}", ((rootCommand.Parse(args).Invoke()) == 0 ? "Success":"Error")));
			Logger.writeResults(results, targets.Select(element => element.ToString()).ToList().ToArray());
			Logger.writeProcessLogs(logs);
      return;
    }
	}
}
