using OfficeIMO;
using OfficeIMO.Visio;
using OfficeIMO.Core;

using System.CommandLine;
using System.CommandLine.Parsing;
using System.Linq;
using System.Collections.Generic;
using System.Reflection;
using System;
using System.IO;
using System.IO.Packaging;


namespace VisioMermaidGen {
	public class Program {

		private static readonly string name = Assembly.GetExecutingAssembly().GetName().Name;
		public static int InspectFiles(FileInfo[] files) {
			var exitCode = 0;
			foreach(FileInfo file in files) {
				try {
		
						if (source is null){
							Console.Error.WriteLine(String.Format("Source file {0} not read", file.FullName));
							exitCode = 1;
							continue;
						}
						InspectDocument(file.FullNAme);
				} catch (InvalidDataException e) {
					throw new InvalidOperationException( "Failed to inspect Access document.", e);
				}
			}
			return exitCode;
		}

		public static int InspectDocument(string inputfile) {
			VisioDocument document = VisioDocument.Load(inputfile);
	
			Console.WriteLine("Pages: " + document.Pages.Count);
			foreach (VisioPage page in  document.Pages) {
				Logger.Log(String.Format("Page: \"{0}\"\nShapes: {1}\nConnectors: {2}", page.NameU, page.Shapes.Count, page.Connectors.Count));
				if (page.Shapes.Count > 0) {
					Logger.Log("Shapes:");
					foreach (VisioShape obj in page.Shapes) {
						Logger.Log(String.Format("Id: {0}: Name: \"{1}\" Master Name: \"{2}\"", obj.Id, obj.NameU, obj.MasterNameU));
					}
				}

				if (page.Connectors.Count > 0) {
					Logger.Log("Connectors:");
					foreach (VisioConnector obj in page.Connectors) {
						Logger.Log(String.Format("Id: {0} From: \"{1}\" To: \"{2}\"", obj.Id, obj.From.NameU, obj.To.NameU));
					}
				}
      			return 0;
		}

		public static void Main(string[] args) {
			// https://learn.microsoft.com/en-us/dotnet/api/system.io.fileinfo?view=netframework-4.8
			Argument <FileInfo[]>filesArgiment = new("files") {
				Arity = ArgumentArity.OneOrMore,
				Description = "files to examine"
			};

      // https://learn.microsoft.com/en-us/dotnet/api/system.commandline.rootcommand?view=net-11.0-pp&viewFallbackFrom=netframework-4.8
			RootCommand rootCommand = new ("Examine Visio file. Extract Shapes and Connectors");
			rootCommand.Arguments.Add(filesArgiment);
			// https://learn.microsoft.com/en-us/dotnet/api/system.commandline.command.setaction?view=net-11.0-pp&viewFallbackFrom=netframework-4.8
      // https://learn.microsoft.com/en-us/dotnet/api/system.commandline.parseresult?view=net-11.0-pp&viewFallbackFrom=netframework-4.8
			rootCommand.SetAction((ParseResult parseResult) => InspectFiles(parseResult.GetValue(filesArgiment)!));
      Console.Error.WriteLine(String.Format("Status: {0}", ((rootCommand.Parse(args).Invoke()) == 0 ? "Success":"Error")));
      return;
    }
	}
}
