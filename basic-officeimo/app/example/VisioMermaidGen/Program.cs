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

		public static int InspectFiles(FileInfo[] files, String[] selectedPages, String[] selectedShapes) {
			var exitCode = 0;
			foreach(FileInfo file in files) {
				try {
          VisioDocument source = VisioDocument.Load(file.FullName);
          if (source is null){
            Console.Error.WriteLine(String.Format("Source file {0} not readable", file.FullName));
            exitCode = 1;
            continue;
          }
          InspectDocument(source, selectedPages, selectedShapes);
				} catch (InvalidDataException e) {
					throw new InvalidOperationException( "Failed to inspect Access document.", e);
				}
			}
			return exitCode;
		}

		public static int InspectDocument(VisioDocument document, String[] selectedPages, String[] selectedShapes ) {
      
      String selectedPage = selectedPages.Length > 0 ? selectedPages.First() : null;
      String selectedShape = selectedShapes.Length > 0 ? selectedShapes.First() : null;
      if (selectedPage == null) {
				Console.WriteLine(String.Format("Pages: {0} ({1} pages)", String.Join(",", document.Pages.Select(p => String.Format("\"{0}\"", p.NameU)).ToList()), document.Pages.Count()));
				return -1;
			}
      
			var flowcharts = new List<Flowchart>{};
      // https://learn.microsoft.com/en-us/office/vba/api/visio.shape.nameu
      IEnumerable<VisioPage> pages = selectedPage!= null ? document.Pages.Where((obj) => obj.NameU.Contains(selectedPage)).ToList() : document.Pages;
			if (pages.Any()) {

        Console.WriteLine("Pages: " + pages.Count());
        foreach (VisioPage page in  pages) {
					IEnumerable<VisioShape> shapes = selectedShape!= null ?  page.Shapes.Where((obj) => obj.NameU.Contains(selectedShape)).ToList() : page.Shapes;
          var flowchart = new Flowchart();
          if (selectedShape == null)
            Console.WriteLine(String.Format("Page: \"{0}\"\nShapes: {1}\nConnectors: {2}", page.NameU, page.Shapes.Count, page.Connectors.Count));
          if (shapes.Any()) {
            Console.Error.WriteLine("Shapes:");
            foreach (VisioShape shape in shapes) {
              var node = new Node(shape);
              flowchart.AddNode(node);
              // https://learn.microsoft.com/en-us/office/vba/api/visio.shape.master
              // https://learn.microsoft.com/en-us/office/vba/api/visio.shape.mastershape
              // https://github.com/EvotecIT/OfficeIMO/blob/master/Sources/OfficeIMO.Visio/VisioShape.cs#L127
              // MasterNameU => Master?.NameU ?? NameU
              Console.Error.WriteLine(String.Format("Id: {0}: Name: \"{1}\" Master Name: \"{2}\" Text: \"{3}\"", node.Id, node.NameU, node.MasterNameU, (node.Text ?? "").Trim()));
            }
					} else {
						Console.Error.WriteLine(String.Format("No shape: \"{0}\"", selectedShape));
          }

					if (selectedShape == null) {
            if (page.Connectors.Count > 0) {
              Console.Error.WriteLine("Connectors:");
              foreach (VisioConnector connector in page.Connectors) {
                // NOTE: https://github.com/EvotecIT/OfficeIMO/blob/master/Sources/OfficeIMO.Visio/EndArrow.cs
                // enum only defines 0,1 and 13
                var edge = new Edge(connector);
                flowchart.Edges.Add(edge);
                var beginArrow = edge.BeginArrow!=null ? String.Format("BeginArrow: {0}", edge.BeginArrow) : "";
                var endArrow = edge.EndArrow!=null ? String.Format("EndArrow: {0}", edge.EndArrow) : "";

                Console.WriteLine(String.Format("Id: {0} From: \"{1}\" To: \"{2}\" {3} {4} {5}", edge.Id, edge.FromNameU, edge.ToNameU, (edge.Label != null ? String.Format("Label: \"{0}\"", edge.Label.Trim()) : ""), beginArrow, endArrow));
              }
            }
          }
          flowcharts.Add(flowchart);
        }
        Console.WriteLine(MermaidSerializer.Serialize(flowcharts.Last()));
      } else {
				Console.Error.WriteLine(String.Format("No page: \"{0}\"", selectedPage));
			}
      return 0;
		}
		public static void Main(string[] args) {
			// https://learn.microsoft.com/en-us/dotnet/api/system.io.fileinfo?view=netframework-4.8
			Argument <FileInfo[]>filesArgument = new("files") {
				Arity = ArgumentArity.OneOrMore,
				Description = "files to examine"
			};
      Option<String[]> pageOption = new Option<String[]>("--page") {
        Arity = ArgumentArity.ZeroOrMore,
        Description = "Page to convert. A fragment of name is sufficient"
      };

      Option<String[]> shapeOption = new Option<String[]>("--shape") {
        Arity = ArgumentArity.ZeroOrMore,
        Description = "Shape to convert. A fragment of name is sufficient"
      };

      // https://learn.microsoft.com/en-us/dotnet/api/system.commandline.rootcommand?view=net-11.0-pp&viewFallbackFrom=netframework-4.8
			RootCommand rootCommand = new ("Examine Visio file. Extract Shapes and Connectors");
			rootCommand.Arguments.Add(filesArgument);
      rootCommand.Options.Add(shapeOption);
      rootCommand.Options.Add(pageOption);

			// https://learn.microsoft.com/en-us/dotnet/api/system.commandline.command.setaction?view=net-11.0-pp&viewFallbackFrom=netframework-4.8
      // https://learn.microsoft.com/en-us/dotnet/api/system.commandline.parseresult?view=net-11.0-pp&viewFallbackFrom=netframework-4.8
			rootCommand.SetAction((ParseResult parseResult) => {
        String[] selectedPages = parseResult.GetValue(pageOption);
        String[] selectedShapes = parseResult.GetValue(shapeOption);
        FileInfo[] files = parseResult.GetValue(filesArgument);
        InspectFiles(parseResult.GetValue(filesArgument)!, selectedPages, selectedShapes);
      });
      Console.Error.WriteLine(String.Format("Status: {0}", ((rootCommand.Parse(args).Invoke()) == 0 ? "Success":"Error")));
      return;
    }
	}
}

