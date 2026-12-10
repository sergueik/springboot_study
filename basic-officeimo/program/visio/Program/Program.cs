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
	public enum ExtractionTarget {
		Shapes,
		Connectors
	}

	public class Program {
		private static bool debug = false;
		public static bool Debug { set { debug = value; } }
		private static string inputfile = null;
		private static ExtractionTarget[] targets = (ExtractionTarget[])Enum.GetValues(typeof(ExtractionTarget));

		public  static void Main(string[] args) {

			if (Debugger.IsAttached) {
				debug = true;
				System.Diagnostics.Debug.AutoFlush = true;
			}
			var parseArgs = new ParseArgs(System.Environment.CommandLine);

			try {
				targets = ParseExtractionTargets(parseArgs, "extract");
			} catch (ArgumentException e) {
				Logger.Log(String.Format("Invalid extract argument value: {0}", e.Message));
				usage();
				Environment.Exit(1);
			}

			if (parseArgs.GetMacro("debug") != String.Empty)
				debug = true;
			if (parseArgs.GetMacro("help") != String.Empty) {
				usage();
				Environment.Exit(0);
			}
			if (debug)
				targets = (ExtractionTarget[])Enum.GetValues(typeof(ExtractionTarget));
			else if (parseArgs.GetMacro("extract") == String.Empty) {
				Logger.Log("Missing argument: extract");
				usage();
				Environment.Exit(1);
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
						Logger.Log(String.Format("Id: {0}: Name: \"{1}\" Master Name: \"{2}\"", obj.Id, obj.NameU, obj.MasterNameU));
					}
				}

				if (page.Connectors.Count > 0) {
					Logger.Log("Connectors:");
					foreach (VisioConnector obj in page.Connectors) {
						Logger.Log(String.Format("Id: {0} From: \"{1}\" To: \"{2}\"", obj.Id, obj.From.NameU, obj.To.NameU));
					}
				}
			}
		}

		public static ExtractionTarget[] ParseExtractionTargets(ParseArgs args, string name) {
			string value = args.GetMacro(name);

			if (String.IsNullOrEmpty(value))
				return new[] { ExtractionTarget.Shapes };

			var result = new List<ExtractionTarget>();

			foreach (string item in value.Split(',')) {
				ExtractionTarget target;

				if (!Enum.TryParse<ExtractionTarget>(
					    item.Trim(), true, out target)
				    || !Enum.IsDefined(typeof(ExtractionTarget), target)) {
					throw new ArgumentException(
						"Invalid extraction target: " + item);
				}

				if (!result.Contains(target))
					result.Add(target);
			}

			return result.ToArray();
		}

		private static void usage()
		{
			var values =	new List<ExtractionTarget> { };
			values.AddRange((IEnumerable<ExtractionTarget>)Enum.GetValues(typeof(ExtractionTarget)));
			Logger.Log(String.Format(@"Usage: {0} -extract=[{1}] -inputfile=<filename> -outputfile=<filename>", Assembly.GetExecutingAssembly().GetName().Name, String.Join(",", values.Select(element => element.ToString()).ToList().ToArray())));
		}
	}
}