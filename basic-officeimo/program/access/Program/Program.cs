using OfficeIMO;
using OfficeIMO.Core;
using OfficeIMO.Access;
using System;
using System.Linq;
using System.Collections.Generic;
using System.Reflection;
using System.Diagnostics;
using Utils;

/**
 * Copyright 2026 Serguei Kouzmine
 */

namespace Program {
	public enum ExtractionTarget  {
		Modules,
		Forms,
		Queries,
		Reports,
		Tables,
		References
	}

	public class Program {
		private static bool debug = false;
		public static bool Debug { set { debug = value; } }
		private static bool json = false;
		private static bool writeLogs = false;
		private static string inputfile = null;
		private static ExtractionTarget[] targets = (ExtractionTarget[]) Enum.GetValues(typeof(ExtractionTarget));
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

			if (parseArgs.GetMacro("json") != String.Empty)
				json = true;
			if (parseArgs.GetMacro("logs") != String.Empty)
				writeLogs = true;
			if (debug)
				inputfile = "basic.accdb";
			else if (parseArgs.GetMacro("inputfile") != String.Empty){
				inputfile = parseArgs.GetMacro("inputfile");
			}
			else {
				Logger.Log("Missing argument: inputfile");
				Environment.Exit(1);
			}
			
            var fileTypeDetector = new FileTypeDetector(inputfile);
            if (fileTypeDetector.Detect().IndexOf("access", StringComparison.OrdinalIgnoreCase) < 0) { 
                Logger.Log(String.Format("Source file {0} not access database", inputfile ));
				Environment.Exit(1);
            }

			foreach (ExtractionTarget target in targets )
				results.Add(target.ToString(), new List<string>());
			AccessDocument source = AccessDocument.Load(inputfile, new AccessLoadOptions { AccessMode = DocumentAccessMode.ReadOnly });
			// https://github.com/EvotecIT/OfficeIMO/blob/master/OfficeIMO.Access/Model/AccessOpaqueValue.cs
			logs.Add(String.Format("Opened {0} bytes: {1} streams", source.NativeProperties.Length, source.ApplicationStreams.Count));
			if (targets.Contains(ExtractionTarget.Modules)) {
				var result = results["Modules"];
				if (source.VbaProject != null && source.VbaProject.Modules.Count > 0) {
					foreach (AccessVbaModuleInfo module in source.VbaProject.Modules)
						result.Add(module.Source ?? module.SourceLimitation);
					foreach (AccessVbaReferenceInfo reference in source.VbaProject.References)
						result.Add(String.Format("{0}: {1}", reference.Name, reference.LibraryId));
				}
			}
			if (targets.Contains(ExtractionTarget.Forms)) {
				var result = results["Forms"];
				if (source.Forms.Count != 0) {
					foreach (AccessApplicationObject obj in source.Forms) {
						result.Add(String.Format("{0}: {1}", obj.Name, (obj.Definition != null) ? obj.Definition.RecordSource : ""));
						foreach (AccessStorageStream stream in obj.Streams)
							result.Add(String.Format("{0}: {1} bytes", stream.Path, stream.Payload.GetBytes().Length));
					}
				}
			}
			if (targets.Contains(ExtractionTarget.Reports)) {
				var result = results["Reports"];
				if (source.Reports.Count != 0) {
					foreach (AccessApplicationObject obj in source.Reports) {
						result.Add(String.Format("Report {0}:", obj.Name));
						foreach (PropertyInfo property in obj.GetType().GetProperties())
							result.Add(String.Format("{0}: {1}", property.Name, property.PropertyType.Name));
						foreach (AccessStorageStream stream in obj.Streams)
							result.Add(String.Format("{0}: {1} bytes", stream.Path, stream.Payload.GetBytes().Length));
					}
				}
			}
			if (targets.Contains(ExtractionTarget.Queries)) {
				var result = results["Queries"];
				if (source.Queries.Count != 0)
					foreach (AccessQueryDefinition queryDefinition in source.Queries)
						result.Add(String.Format("Query: {0}\n{1}", queryDefinition.Name, (queryDefinition.HasSql ? queryDefinition.Sql : "SQL unavailable")));
			}
			if (json) 
				Logger.Log(Logger.writeJson(results, targets.Select(element => element.ToString()).ToList().ToArray(), logs, writeLogs));
			else {
				if (writeLogs)
					Logger.writeProcessLogs(logs);
				Logger.writeResults(results, targets.Select(element => element.ToString()).ToList().ToArray());
			}
		}

		public static ExtractionTarget[] ParseExtractionTargets(ParseArgs args, string name) {
			string value = args.GetMacro(name);

			if (String.IsNullOrEmpty(value))
				return new[] { ExtractionTarget.Modules };

			var result = new List<ExtractionTarget>();

			foreach (string item in value.Split(',')) {
				ExtractionTarget target;

				if (!Enum.TryParse<ExtractionTarget>( item.Trim(), true, out target) || !Enum.IsDefined(typeof(ExtractionTarget), target))
					throw new ArgumentException( "Invalid extraction target: " + item);

				if (!result.Contains(target))
					result.Add(target);
			}

			return result.ToArray();
		}

		private static void usage(){
			Logger.Log(String.Format( @"Usage: {0} -extract=[{1}] -inputfile=<filename>",  Assembly.GetExecutingAssembly().GetName().Name, String.Join(",", new List<ExtractionTarget> (targets).Select(element => element.ToString()).ToList().ToArray())));
		}
	}
}
