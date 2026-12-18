using OfficeIMO;
using OfficeIMO.Core;
using OfficeIMO.Excel;
using System;
using System.Linq;
using System.Collections.Generic;
using System.Reflection;
using System.Diagnostics;
using System.Text;

using Utils;

/**
 * Copyright 2026 Serguei Kouzmine
 */

namespace Program {
	public enum ExtractionTarget {
		Macros,
		Modules
	}

	public class Program {
		private static bool debug = false;
		public static bool Debug { set { debug = value; } }
		private static string inputfile = null;
		private static ExtractionTarget[] targets = (ExtractionTarget[])Enum.GetValues(typeof(ExtractionTarget));
		private static Dictionary<string, List<string>> results = new Dictionary<string, List<string>> {};
		private static List<string> logs = new List<string>();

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
				inputfile = "macro-enabled_workbook1.xlsm";
			else if (parseArgs.GetMacro("inputfile") != String.Empty) {
				inputfile = parseArgs.GetMacro("inputfile");
			} else {
				Logger.Log("Missing argument: inputfile");
				Environment.Exit(1);
			}
			foreach (ExtractionTarget target in targets ) {
				results.Add(target.ToString(), new List<string>());
			}
			ExcelDocument source = ExcelDocument.Load(inputfile, new ExcelLoadOptions { AccessMode = DocumentAccessMode.ReadOnly });

			if (targets.Contains(ExtractionTarget.Modules)) {
				var result = results["Modules"];
				// https://github.com/EvotecIT/OfficeIMO/blob/master/OfficeIMO.Access/Model/AccessOpaqueValue.cs
				// https://github.com/EvotecIT/OfficeIMO/blob/master/OfficeIMO.Excel/ExcelDocument.VbaSource.cs
				// https://github.com/EvotecIT/OfficeIMO/blob/master/OfficeIMO.Core/Documents/Vba/OfficeVbaProject.cs
				OfficeVbaProjectInfo info = source.InspectVbaProject();
				logs.Add(String.Format("Opened {0}: {1}", info.PartUri, String.Join(",", info.ModuleNames)));

				OfficeVbaProject project = source.ReadVbaProject();
				List<OfficeVbaModule> modules = project.Modules.Where(module => module.Kind == OfficeVbaModuleKind.Document).ToArray().ToList();
				if (modules.Count > 0) {
					foreach (OfficeVbaModule module in modules)
						result.Add(module.Source ?? "source not available");
				}
			}
			if (targets.Contains(ExtractionTarget.Macros)) {
				var result = results["Macros"];
				byte[] macros = source.ExtractMacros();
				if (macros != null) {
					result.Add(String.Format("Macros: {0}", Encoding.ASCII.GetString(macros)));
				}
			}
			Logger.writeProcessLogs(logs);
			Logger.writeResults(results, targets.Select(element => element.ToString()).ToList().ToArray());
		}

		public static ExtractionTarget[] ParseExtractionTargets(ParseArgs args, string name) {
			string value = args.GetMacro(name);

			if (String.IsNullOrEmpty(value))
				return new[] { ExtractionTarget.Macros };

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

		private static void usage(){
			var values = new List<ExtractionTarget> { };
			values.AddRange((IEnumerable<ExtractionTarget>) Enum.GetValues(typeof(ExtractionTarget)));
			Logger.Log(String.Format( @"Usage: {0} -extract=[{1}] -inputfile=<filename>",  Assembly.GetExecutingAssembly().GetName().Name, String.Join(",", values.Select(element => element.ToString()).ToList().ToArray())));
		}

	}
}