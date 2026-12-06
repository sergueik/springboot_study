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
		private static string inputfile = null;
		private static ExtractionTarget[] targets = (ExtractionTarget[]) Enum.GetValues(typeof(ExtractionTarget));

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
				inputfile = "basic.accdb";
			else if (parseArgs.GetMacro("inputfile") != String.Empty){
				inputfile = parseArgs.GetMacro("inputfile");
			}
			else {
				Logger.Log("Missing argument: inputfile");
				Environment.Exit(1);
			}

			AccessDocument source = AccessDocument.Load(inputfile, new AccessLoadOptions { AccessMode = DocumentAccessMode.ReadOnly });
			// https://github.com/EvotecIT/OfficeIMO/blob/master/OfficeIMO.Access/Model/AccessOpaqueValue.cs
			Logger.Log(String.Format("Opened {0} bytes: {1} streams", source.NativeProperties.Length, source.ApplicationStreams.Count));
			// Console.Error.WriteLine(String.Format("Opened {0} {1}", source.NativeProperties.NativeType, source.ApplicationStreams.Count));
			if (targets.Contains(ExtractionTarget.Modules)) {
				if (source.VbaProject != null && source.VbaProject.Modules.Count > 0) {
					Logger.Log(String.Format("{0} Modules:", source.VbaProject.Modules.Count));
					foreach (AccessVbaModuleInfo module in source.VbaProject.Modules)
						Logger.Log(module.Source ?? module.SourceLimitation);
					foreach (AccessVbaReferenceInfo reference in source.VbaProject.References)
						Logger.Log(String.Format("{0}: {1}", reference.Name, reference.LibraryId));
				} else {
					Logger.Log("No Modules");
				}
			}
			if (targets.Contains(ExtractionTarget.Forms)) {
				if (source.Forms.Count != 0) {
					Logger.Log(String.Format("{0} Forms:", source.Forms.Count));
					foreach (AccessApplicationObject obj in source.Forms) {
						Logger.Log(String.Format("{0}: {1}", obj.Name, (obj.Definition != null) ? obj.Definition.RecordSource : ""));
						foreach (AccessStorageStream stream in obj.Streams)
							Logger.Log(String.Format("{0}: {1} bytes", stream.Path, stream.Payload.GetBytes().Length));
					}
				} else {
					Logger.Log("No Forms");
				}
			}
			if (targets.Contains(ExtractionTarget.Reports)) {
				if (source.Reports.Count != 0) {
					Logger.Log(String.Format("{0} Reports:", source.Reports.Count));
					foreach (AccessApplicationObject obj in source.Reports) {

						Logger.Log(String.Format("Report {0}:", obj.Name));
						foreach (PropertyInfo property in obj.GetType().GetProperties()) {
							Logger.Log(String.Format("{0}: {1}",
								property.Name,
								property.PropertyType.Name));
						}
						foreach (AccessStorageStream stream in obj.Streams)
							Logger.Log(String.Format("{0}: {1} bytes", stream.Path, stream.Payload.GetBytes().Length));
					}
				} else {
					Logger.Log("No Reports");
				}
			}
			if (targets.Contains(ExtractionTarget.Queries)) {
				if (source.Queries.Count != 0) {
					Logger.Log(String.Format("{0} Queries:", source.Queries.Count));
					foreach (AccessQueryDefinition queryDefinition in source.Queries)
						Logger.Log(String.Format("Query: {0}\n{1}", queryDefinition.Name, (queryDefinition.HasSql ? queryDefinition.Sql : "SQL unavailable")));
				} else {
					Logger.Log("No Queries");
				}
			}
		}

		public static ExtractionTarget[] ParseExtractionTargets(ParseArgs args, string name) {
			string value = args.GetMacro(name);

			if (String.IsNullOrEmpty(value))
				return new[] { ExtractionTarget.Modules };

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
			var values =	new List<ExtractionTarget> { };
			values.AddRange((IEnumerable<ExtractionTarget>) Enum.GetValues(typeof(ExtractionTarget)));
			Logger.Log(String.Format( @"Usage: {0} -extract=[{1}] -inputfile=<filename> -outputfile=<filename>",  Assembly.GetExecutingAssembly().GetName().Name, String.Join(",", values.Select(element => element.ToString()).ToList().ToArray())));
		}
	}
}
