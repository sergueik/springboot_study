using System;
using System.IO;
using System.Linq;

using System.Collections.Generic;
using System.Reflection;
using System.Diagnostics;
using System.Text;

using OfficeIMO.Visio;
using OfficeIMO.Core;

using Utils;
using Model;

namespace Program {

	public class Program {
		private static bool debug = false;
		public static bool Debug { set { debug = value; } }
		private static string inputfile = null;
		private static string inputPage = null;
		private static string inputShape = null;
		private static bool dump = false;

		public  static void Main(string[] args) {

			if (Debugger.IsAttached) {
				debug = true;
				System.Diagnostics.Debug.AutoFlush = true;
			}
			var parseArgs = new ParseArgs(System.Environment.CommandLine);

			if (parseArgs.GetMacro("debug") != String.Empty)
				debug = true;
			if (parseArgs.GetMacro("help") != String.Empty) {
				usage();
				Environment.Exit(0);
			}

			if (debug)
				inputfile = "sample.vsdx";
			else if (parseArgs.GetMacro("inputfile") != String.Empty) {
				inputfile = parseArgs.GetMacro("inputfile");
			} else {
				Logger.Log("Missing argument: inputfile");
				Environment.Exit(1);
			}

			if (parseArgs.GetMacro("dump") != String.Empty)
				dump = true;
			if (Debugger.IsAttached) {
				inputPage = "Page-1";
			} else if (parseArgs.GetMacro("page") != String.Empty)
				inputPage = parseArgs.GetMacro("page");
			if (parseArgs.GetMacro("shape") != String.Empty)
				inputShape = parseArgs.GetMacro("shape");

			VisioDocument document = VisioDocument.Load(inputfile);
			if (inputPage == null) {
				Logger.Log(String.Format("Pages: {0} ({1} pages)", String.Join(",", document.Pages.Select(p => String.Format("\"{0}\"", p.NameU)).ToList()), document.Pages.Count));
				return;
			}
			var flowcharts = new List<Flowchart>{};
			// https://learn.microsoft.com/en-us/office/vba/api/visio.shape.nameu
			IEnumerable<VisioPage> pages = inputPage!= null ? document.Pages.Where((obj) => obj.NameU.Contains(inputPage)).ToList() : document.Pages;
			if (pages.Any()) {
				foreach (VisioPage page in pages) {
					IEnumerable<VisioShape> shapes = inputShape!= null ?  page.Shapes.Where((obj) => obj.NameU.Contains(inputShape)).ToList() : page.Shapes;
					var flowchart = new Flowchart();
					if (inputShape == null)
						Logger.Log(String.Format("Page: \"{0}\"\nShapes: {1}\nConnectors: {2}", page.NameU, page.Shapes.Count, page.Connectors.Count));
					if (shapes.Any()) {
						Logger.Log("Shapes:");
						foreach (VisioShape shape in shapes) {
							var node = new Node(shape);
							flowchart.AddNode(node);
							// https://learn.microsoft.com/en-us/office/vba/api/visio.shape.master
							// https://learn.microsoft.com/en-us/office/vba/api/visio.shape.mastershape
							// https://github.com/EvotecIT/OfficeIMO/blob/master/Sources/OfficeIMO.Visio/VisioShape.cs#L127
							// MasterNameU => Master?.NameU ?? NameU
							Logger.Log(String.Format("Id: {0}: Name: \"{1}\" Master Name: \"{2}\" Text: \"{3}\"", node.Id, node.NameU, node.MasterNameU, (node.Text ?? "").Trim()));
						}
					} else {
						Logger.Log(String.Format("No shape: \"{0}\"", inputShape));
					}
					if (inputShape == null)
						if (page.Connectors.Count > 0) {
							Logger.Log("Connectors:");
							foreach (VisioConnector connector in page.Connectors) {

								// NOTE: https://github.com/EvotecIT/OfficeIMO/blob/master/Sources/OfficeIMO.Visio/EndArrow.cs
								// enum only defines 0,1 and 13
								var edge = new Edge(connector);
								flowchart.Edges.Add(edge);
								var beginArrow = edge.BeginArrow!=null ? String.Format("BeginArrow: {0}", edge.BeginArrow) : "";
								var endArrow = edge.EndArrow!=null ? String.Format("EndArrow: {0}", edge.EndArrow) : "";

								Logger.Log(String.Format("Id: {0} From: \"{1}\" To: \"{2}\" {3} {4} {5}", edge.Id, edge.FromNameU, edge.ToNameU, (edge.Label != null ? String.Format("Label: \"{0}\"", edge.Label.Trim()) : ""), beginArrow, endArrow));

							}
					}
					flowcharts.Add(flowchart);
				}
				Logger.Log(MermaidSerializer.Serialize(flowcharts.First()));
			} else {
				Logger.Log(String.Format("No page: \"{0}\"", inputPage));
			}
		}

		private static void usage() {
			Logger.Log(String.Format(@"Usage: {0} [-page=<page>] [-shape=<shape>] -inputfile=<filename>", Assembly.GetExecutingAssembly().GetName().Name));
		}
	}
}
