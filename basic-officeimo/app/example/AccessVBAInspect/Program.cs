using OfficeIMO.Access;
using OfficeIMO.Core;
using OfficeIMO;

using System.Linq;
using System.Collections.Generic;
using System;
using System.IO;
using System.IO.Packaging;

/**
 * Copyright 2026 Serguei Kouzmine
 */
namespace AccessVBAInspect {
    public class Program {
        public enum ExtractionTarget {
            Modules,
            Forms,
            Queries,
            References
        }
        private ExtractionTarget[] targets = (ExtractionTarget[])Enum.GetValues(typeof(ExtractionTarget));
        private Dictionary<string, List<string>> results = new Dictionary<string, List<string>> { };
        public Dictionary<string, List<string>> Results { get { return results; } }
        private List<string> logs = new List<string>();
        public List<string> Logs { get { return logs; } }

        public int InspectFiles(FileInfo[] files, ExtractionTarget[] targets) {
            if (targets.Length == 0) {
                var items = new List<ExtractionTarget> { ExtractionTarget.Modules };
                targets = items.ToArray();
            }
            logs.Add(String.Format(@"Extracting: {0} from {1}", String.Join(",", targets.Select(element => element.ToString()).ToList().ToArray()), files[0].FullName));
            var exitCode = 0;
            foreach (FileInfo file in files) {
                try {
                    FileTypeDetector fileTypeDetector = new FileTypeDetector(file.FullName);
                    if (fileTypeDetector.Detect().IndexOf("access", StringComparison.OrdinalIgnoreCase) < 0) { 
                        logs.Add(String.Format("Source file {0} not access database", file.FullName));
                        exitCode = 1;
                        continue;
                    }
                    using (AccessDocument source = AccessDocument.Load(file.FullName, new AccessLoadOptions { AccessMode = DocumentAccessMode.ReadOnly })) {
                        if (source is null) {
                            logs.Add(String.Format("Source file {0} not read", file.FullName));
                            exitCode = 1;
                            continue;
                        }
                        InspectDocument(source, targets);
                    }
                } catch (InvalidDataException e) {
                    throw new InvalidOperationException("Failed to inspect Access document.", e);
                }
            }
            return exitCode;
        }

        public int InspectDocument(AccessDocument source, ExtractionTarget[] targets) {
            foreach (ExtractionTarget target in targets)
                results.Add(target.ToString(), new List<string>());
            if (targets.Contains(ExtractionTarget.Modules))
                if (source.VbaProject != null && source.VbaProject.Modules.Count > 0)
                    foreach (AccessVbaModuleInfo module in source.VbaProject.Modules)
                        results["Modules"].Add(module.Source ?? module.SourceLimitation);
            if (targets.Contains(ExtractionTarget.Forms)) {

                if (source.Forms.Count != 0) {
                    foreach (AccessApplicationObject form in source.Forms) {
                        results["Forms"].Add($"{form.Name}: {form.Definition?.RecordSource}");
                        foreach (AccessStorageStream stream in form.Streams)
                            results["Forms"].Add($"{stream.Path}: {stream.Payload.GetBytes().Length} bytes");
                    }
                }
            }
            if (targets.Contains(ExtractionTarget.Queries))
                if (source.Queries.Count != 0)
                    foreach (AccessQueryDefinition queryDefinition in source.Queries)
                        results["Queries"].Add(String.Format("Query: {0}\n{1}", queryDefinition.Name, ((queryDefinition.HasSql) ? queryDefinition.Sql : "SQL unavailable")));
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
