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
		
			VisioDocument source = VisioDocument.Load(file.FullName);
						if (source is null){
							Console.Error.WriteLine(String.Format("Source file {0} not read", file.FullName));
							exitCode = 1;
							continue;
						}
						InspectDocument(source);
				} catch (InvalidDataException e) {
					throw new InvalidOperationException( "Failed to inspect Access document.", e);
				}
			}
			return exitCode;
		}

		public static int InspectDocument(VisioDocument document) {
	
			var flowcharts = new List<Flowchart>{};
			// https://learn.microsoft.com/en-us/office/vba/api/visio.shape.nameu
			Console.WriteLine("Pages: " + document.Pages.Count);
			foreach (VisioPage page in  document.Pages) {
				var flowchart = new Flowchart();
				Console.Error.WriteLine(String.Format("Page: \"{0}\"\nShapes: {1}\nConnectors: {2}", page.NameU, page.Shapes.Count, page.Connectors.Count));
				if (page.Shapes.Count > 0) {
					Console.Error.WriteLine("Shapes:");
					foreach (VisioShape shape in page.Shapes) {
						var node = new Node(shape);
						flowchart.AddNode(node);
						// https://learn.microsoft.com/en-us/office/vba/api/visio.shape.master
						// https://learn.microsoft.com/en-us/office/vba/api/visio.shape.mastershape
						// https://github.com/EvotecIT/OfficeIMO/blob/master/Sources/OfficeIMO.Visio/VisioShape.cs#L127
						// MasterNameU => Master?.NameU ?? NameU
						Console.Error.WriteLine(String.Format("Id: {0}: Name: \"{1}\" Master Name: \"{2}\" Text: \"{3}\"", node.Id, node.NameU, node.MasterNameU, (node.Text ?? "").Trim()));
					}
				}

				if (page.Connectors.Count > 0) {
					Console.Error.WriteLine("Connectors:");
					foreach (VisioConnector connector in page.Connectors) {
						// NOTE: https://github.com/EvotecIT/OfficeIMO/blob/master/Sources/OfficeIMO.Visio/EndArrow.cs
						// enum only defines 0,1 and 13
						var edge = new Edge(connector);
						flowchart.Edges.Add(edge);
						var beginArrow = edge.BeginArrow!=null ? String.Format("BeginArrow: {0}", edge.BeginArrow) : "";
						var endArrow = edge.EndArrow!=null ? String.Format("EndArrow: {0}", edge.EndArrow) : "";

						Console.Error.WriteLine(String.Format("Id: {0} From: \"{1}\" To: \"{2}\" {3} {4} {5}", edge.Id, edge.FromNameU, edge.ToNameU, (edge.Label != null ? String.Format("Label: \"{0}\"", edge.Label.Trim()) : ""), beginArrow, endArrow));
					}
				}
				flowcharts.Add(flowchart);
			}
			Console.Error.WriteLine(MermaidSerializer.Serialize(flowcharts.Last()));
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

