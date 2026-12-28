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
		private static int errors = 0;
		public static bool Debug { set { debug = value; } }
		private static string inputfile = null;
		private static string selectedPage = null;
		private static string selectedShape = null;
		private static bool dump = false;
		private static bool deep = false;
		private static bool legacy = false;

		public static void Main(string[] args) {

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
			if (parseArgs.GetMacro("deep") != String.Empty)
				deep = true;
			if (parseArgs.GetMacro("legacy") != String.Empty)
				legacy = true;
			if (Debugger.IsAttached) {
				selectedPage = "Page-1";
			} else if (parseArgs.GetMacro("page") != String.Empty)
				selectedPage = parseArgs.GetMacro("page");
			if (parseArgs.GetMacro("shape") != String.Empty)
				selectedShape = parseArgs.GetMacro("shape");

          	var fileTypeDetector = new FileTypeDetector(inputfile);
            if (fileTypeDetector.Detect().IndexOf("visio", StringComparison.OrdinalIgnoreCase) < 0) { 
                Logger.Log(String.Format("Source file {0} not a supported version of visio", inputfile ));
				Environment.Exit(1);
            }
			
			if (selectedPage != String.Empty && dump) {
				// .vsdx package uses OPC relationships. Each page XML can have a corresponding relationship file:
				//		visio/pages/pageN.xml
				// 		visio/pages/_rels/pageN.xml.rels
				// this option dumps the page XML
				// the objective is to understand connector endpoint resolution - the page XML itself should be sufficient to 
				// inspect the <Connect> record
				// The relationship file is not normally where shape-to-shape connector endpoints are defined
				// NOTE: Explicit cast required to resolve the conditional expression; preventing the obscure
				// Error CS0173: Type of conditional expression cannot be determined because there is no implicit conversion between 'method group' and 'method group'
				Func<string, string, string> dumpFunc = legacy ? (Func<string, string, string>)Page.dumpXML7zip : Page.dumpXML;
				Logger.Log(dumpFunc(inputfile, selectedPage));
				return;
			}

			VisioDocument document = VisioDocument.Load(inputfile);
			if (selectedPage == null) {
				Logger.Log(String.Format("Pages: {0} ({1} pages)", String.Join(",", document.Pages.Select(p => String.Format("\"{0}\"", p.NameU)).ToList()), document.Pages.Count));
				return;
			}
			var flowcharts = new List<Flowchart>{ };
			// https://learn.microsoft.com/en-us/office/vba/api/visio.shape.nameu
			IEnumerable<VisioPage> pages = selectedPage != null ? document.Pages.Where((obj) => obj.NameU.Contains(selectedPage)).ToList() : document.Pages;
			if (pages.Any()) {
				foreach (VisioPage page in pages) {
					IEnumerable<VisioShape> shapes = selectedShape != null ? page.Shapes.Where((obj) => obj.NameU.Contains(selectedShape)).ToList() : page.Shapes;
					var flowchart = new Flowchart();
					if (selectedShape == null)
						Logger.Log(String.Format("Page: \"{0}\"\nShapes: {1}\nConnectors: {2}", page.NameU, page.Shapes.Count, page.Connectors.Count));
					if (shapes.Any()) {
						Logger.Log("Shapes:");
						foreach (VisioShape shape in shapes) {
							var node = new Node(shape);
							try {
								if (String.IsNullOrEmpty(node.NameU))
									flowchart.AddNode(node, node.Text);
								else
									flowchart.AddNode(node);
							} catch (ArgumentNullException e) {
								Logger.Log(String.Format("Ignoring exception : {0}", e.Message));
								errors++;
							} catch (ArgumentException e) {
								Logger.Log(String.Format("Ignoring exception : {0}", e.Message));
								// errors++;
								// may ignore and still attempt to draw mermaid
							}

							// Node: custom DTO
							Logger.Log(String.Format( "Node: Id: \"{0}\" Name: \"{1}\" Master Name: \"{2}\" Text: \"{3}\"", node.Id, node.NameU, node.MasterNameU, (node.Text ?? "").Trim()));
							if (deep) {
								// Shape: OfficeIMO API
								Logger.Log(String.Format( "Shape: Id: \"{0}\" Type: \"{1}\" ConnectionPoints: {2} Children: {3} Parent: {4}", shape.Id, shape.Type, shape.ConnectionPoints.Count, shape.Children.Count, shape.Parent != null ? shape.Parent.Id : "null"));
	
								// Inspect immediate children of groups
								foreach (VisioShape child in shape.Children)
									Logger.Log(String.Format( "  Child: Id: \"{0}\" NameU: \"{1}\" Master: \"{2}\" Type: \"{3}\" Text: \"{4}\" ConnectionPoints: {5} Children: {6}", child.Id, child.NameU, child.MasterNameU, child.Type, (child.Text ?? "").Trim(), child.ConnectionPoints.Count, child.Children.Count));
							}
						}
					} else {
						Logger.Log(String.Format("No shape: \"{0}\"", selectedShape));
					}
					if (selectedShape == null)
						if (page.Connectors.Count > 0) {
							Logger.Log("Connectors:");
							foreach (VisioConnector connector in page.Connectors) {
	
								// NOTE: https://github.com/EvotecIT/OfficeIMO/blob/master/Sources/OfficeIMO.Visio/EndArrow.cs
								// enum only defines 0,1 and 13
								var edge = new Edge(connector);
								// NOTE: https://github.com/EvotecIT/OfficeIMO/blob/master/Sources/OfficeIMO.Visio/VisioPage.Lengths.cs#L51 
								// adds a truly poetic quality vocabulary of a drawing opetations
								// compared to original VB: Set shape = page.Drop(stencil.Masters("Decision"), x, y)
								// https://learn.microsoft.com/en-us/office/vba/api/visio.shape.master
								// https://learn.microsoft.com/en-us/office/vba/api/visio.document.masters
								//
								flowchart.Edges.Add(edge);
								var beginArrow = String.IsNullOrEmpty(edge.BeginArrow) ? "" : String.Format("BeginArrow: {0}", edge.BeginArrow);
								var endArrow = String.IsNullOrEmpty(edge.EndArrow) ? "" : String.Format("EndArrow: {0}", edge.EndArrow);
	
								Logger.Log(String.Format("Id: {0} From: \"{1}\" To: \"{2}\" {3} {4} {5}", edge.Id, edge.FromNameU, edge.ToNameU, (edge.Label != null ? String.Format("Label: \"{0}\"", edge.Label.Trim()) : ""), beginArrow, endArrow));
	
							}
					}
					flowcharts.Add(flowchart);
				}
				if (errors == 0)
					Logger.Log(MermaidSerializer.Serialize(flowcharts.First()));
				else
					Logger.Log(String.Format("Cannot generate: {0} errors", errors));
			} else {
				Logger.Log(String.Format("No page: \"{0}\"", selectedPage));
			}
		}

		private static void usage() {
			Logger.Log(String.Format(@"Usage: {0} [-page=<page>] [-shape=<shape>] -selectedfile=<filename>", Assembly.GetExecutingAssembly().GetName().Name));
		}
	}
}
