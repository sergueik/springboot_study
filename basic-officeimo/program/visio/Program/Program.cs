using System;
using System.IO;
using OfficeIMO.Visio;
using OfficeIMO;


using System;
using System.Linq;

using System.Collections.Generic;
using System.Reflection;
using System.Diagnostics;
using System.Text;

using Utils;

namespace Program {

	public class Program {
		private static bool debug = false;
		public static bool Debug { set { debug = value; } }
		private static string inputfile = null;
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

			VisioDocument document = VisioDocument.Load(inputfile);
	
			Console.WriteLine("Pages: " + document.Pages.Count);
			foreach (VisioPage page in  document.Pages) {
				Logger.Log(String.Format("Page: \"{0}\"\nShapes: {1}\nConnectors: {2}", page.NameU, page.Shapes.Count, page.Connectors.Count));
				if (page.Shapes.Count > 0) {
					Logger.Log("Shapes:");
					foreach (VisioShape obj in page.Shapes) {
						Logger.Log(String.Format("Id: {0}: Name: \"{1}\" Master Name: \"{2}\" Text: \"{3}\"", obj.Id, obj.NameU, obj.MasterNameU, (obj.Text?? "").Trim()));
					}
				}

				if (page.Connectors.Count > 0) {
					Logger.Log("Connectors:");
					foreach (VisioConnector obj in page.Connectors) {

						// NOTE: https://github.com/EvotecIT/OfficeIMO/blob/master/Sources/OfficeIMO.Visio/EndArrow.cs
						// enum only defines 0,1 and 13
						var beginArrow = obj.BeginArrow.HasValue? String.Format("BeginArrow: {0}", obj.BeginArrow.Value.ToString()) : "" ;
						var endArrow = obj.EndArrow.HasValue? String.Format("EndArrow: {0}", obj.EndArrow.Value.ToString()) : "" ;
					
						Logger.Log(String.Format("Id: {0} From: \"{1}\" To: \"{2}\" {3} {4} {5}", obj.Id, obj.From.NameU, obj.To.NameU, (obj.Label!=null ? String.Format("Label: \"{0}\"", obj.Label.Trim()) : "" ) , beginArrow, endArrow ));

					}
				}
			}
		}

		private static void usage() {
			Logger.Log(String.Format(@"Usage: {0} -extract=[{1}] -inputfile=<filename>", Assembly.GetExecutingAssembly().GetName().Name));
		}
	}
}