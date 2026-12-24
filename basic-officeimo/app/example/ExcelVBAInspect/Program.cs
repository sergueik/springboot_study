using OfficeIMO;
using OfficeIMO.Core;
using OfficeIMO.Excel;
using System;
using System.Linq;
using System.Collections.Generic;
using System.IO;
using System.Reflection;
using System.Diagnostics;
using System.Text;
using System.CommandLine;
using System;
using System.IO;
using System.IO.Packaging;

/**
 * Copyright 2026 Serguei Kouzmine
 */

namespace ExcelVBAInspect {

    public class Program {

        public enum ExtractionTarget {
            Modules,
            Macros
        }
        private ExtractionTarget[] targets = (ExtractionTarget[])Enum.GetValues(typeof(ExtractionTarget));
        private Dictionary<string, List<string>> results = new Dictionary<string, List<string>> { };
        public Dictionary<string, List<string>> Results { get { return results; } }
        private List<string> logs = new List<string>();

        public List<string> Logs { get { return logs; } }

        public int InspectFiles(FileInfo[] files, ExtractionTarget[] targets) {

            logs.Add(String.Format( "Extracting: {0}", String.Join(",", targets.Select( element => element.ToString()).ToArray())));

            int exitCode = 0;

            foreach (FileInfo file in files) {
                try {
                    using (ExcelDocument source = ExcelDocument.Load(file.FullName, new ExcelLoadOptions {
                        AccessMode = DocumentAccessMode.ReadOnly
                    })) {

                        if (source == null) {
                            logs.Add(String.Format( "Source file {0} not read", file.FullName)); 
			    exitCode = 1; 
			    continue;
                        }

                        InspectDocument(source, targets);
                    }
                } catch (InvalidDataException e) {
                    throw new InvalidOperationException( "Failed to inspect Excel document: " + file.FullName, e);
                } catch (Exception e) {
                    logs.Add(String.Format( "Failed to inspect {0}: {1}", file.FullName, e.Message));
                    exitCode = 1;
                }
            }

            return exitCode;
        }

        public int InspectDocument(ExcelDocument source, ExtractionTarget[] targets) {

            foreach (ExtractionTarget target in targets)
                results.Add(target.ToString(), new List<string>());

            if (targets.Contains(ExtractionTarget.Modules)) {

                // https://github.com/EvotecIT/OfficeIMO/blob/master/OfficeIMO.Excel/ExcelDocument.VbaSource.cs
                // https://github.com/EvotecIT/OfficeIMO/blob/master/OfficeIMO.Core/Documents/Vba/OfficeVbaProject.cs

                OfficeVbaProjectInfo info = source.InspectVbaProject();

                logs.Add(String.Format("Opened {0}: {1}", info.PartUri, String.Join(",", info.ModuleNames)));

                OfficeVbaProject project = source.ReadVbaProject();

                List<OfficeVbaModule> modules = project.Modules.Where(module => module.Kind == OfficeVbaModuleKind.Document).ToList();

                if (modules.Count > 0)
                    foreach (OfficeVbaModule module in modules)
                        results["Modules"].Add(module.Source ?? "source not available");
            }

            if (targets.Contains(ExtractionTarget.Macros)) {

                byte[] macros = source.ExtractMacros();

                if (macros != null)
                    results["Macros"].Add(String.Format("Macros: {0}", Encoding.ASCII.GetString(macros)));
            }

            return 0;
        }

        public static ExtractionTarget[] ParseExtractionTargets(string value) {
            return ParseExtractionTargets(value, false) ;
        }
        public static ExtractionTarget[] ParseExtractionTargets(string value, bool strict) {
            var result = new List<ExtractionTarget>();

            foreach (string item in value.Split(',')) {
                ExtractionTarget target;

                if (!Enum.TryParse<ExtractionTarget>(item.Trim(), true, out target) || !Enum.IsDefined(typeof(ExtractionTarget), target)){
                    if (strict) 
                        throw new ArgumentException("Invalid extraction target: " + item);
                    else
                        continue;
                }
                if (!result.Contains(target))
                    result.Add(target);
            }

            return result.ToArray();
        }

    }
}
