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

    public enum ExtractionTarget {
        Modules,
        Macros
    }

    public class Program {

        private static readonly string name =
            Assembly.GetExecutingAssembly().GetName().Name;

        public static int InspectFiles(FileInfo[] files, ExtractionTarget[] targets) {

            Console.Error.WriteLine(String.Format(
                "{0} Extracting: {1}",
                name,
                String.Join(",", targets.Select(
                    element => element.ToString()).ToArray())));

            int exitCode = 0;

            foreach (FileInfo file in files) {
                try {
                    using (ExcelDocument source = ExcelDocument.Load(
                        file.FullName,
                        new ExcelLoadOptions {
                            AccessMode = DocumentAccessMode.ReadOnly
                        })) {

                        if (source == null) {
                            Console.Error.WriteLine(String.Format(
                                "Source file {0} not read",
                                file.FullName));
                            exitCode = 1;
                            continue;
                        }

                        InspectDocument(source, targets);
                    }
                } catch (InvalidDataException e) {
                    throw new InvalidOperationException(
                        "Failed to inspect Excel document: " + file.FullName,
                        e);
                } catch (Exception e) {
                    Console.Error.WriteLine(String.Format(
                        "Failed to inspect {0}: {1}",
                        file.FullName,
                        e.Message));
                    exitCode = 1;
                }
            }

            return exitCode;
        }

        public static int InspectDocument(
            ExcelDocument source,
            ExtractionTarget[] targets) {

            if (targets.Contains(ExtractionTarget.Modules)) {

                // https://github.com/EvotecIT/OfficeIMO/blob/master/OfficeIMO.Excel/ExcelDocument.VbaSource.cs
                // https://github.com/EvotecIT/OfficeIMO/blob/master/OfficeIMO.Core/Documents/Vba/OfficeVbaProject.cs

                OfficeVbaProjectInfo info = source.InspectVbaProject();

                Console.Error.WriteLine(String.Format(
                    "Opened {0}: {1}",
                    info.PartUri,
                    String.Join(",", info.ModuleNames)));

                OfficeVbaProject project = source.ReadVbaProject();

                List<OfficeVbaModule> modules = project.Modules
                    .Where(module =>
                        module.Kind == OfficeVbaModuleKind.Document)
                    .ToList();

                if (modules.Count > 0) {
                    foreach (OfficeVbaModule module in modules) {
                        Console.WriteLine(module.Source ?? "source not available");
                    }
                } else {
                    Console.WriteLine("No Modules");
                }
            }

            if (targets.Contains(ExtractionTarget.Macros)) {

                byte[] macros = source.ExtractMacros();

                if (macros != null) {
                    Console.WriteLine(String.Format(
                        "Macros: {0}",
                        Encoding.ASCII.GetString(macros)));
                } else {
                    Console.WriteLine("No Macros");
                }
            }

            return 0;
        }

        public static void Main(string[] args) {

            // https://learn.microsoft.com/en-us/dotnet/api/system.io.fileinfo

            Argument<FileInfo[]> filesArgument = new Argument<FileInfo[]>("files") {
                Arity = ArgumentArity.OneOrMore,
                Description = "Excel files to examine"
            };

            IEnumerable<string> targets =
                Enum.GetValues(typeof(ExtractionTarget))
                    .Cast<ExtractionTarget>()
                    .Select(element => element.ToString());

            Option<ExtractionTarget[]> extractOption =
                new Option<ExtractionTarget[]>("--extract") {
                    Arity = ArgumentArity.ZeroOrMore,
                    Description =
                        "Content to extract. Accepted values: " +
                        String.Join(",", targets.ToArray())
                };

            RootCommand rootCommand =
                new RootCommand("Examine Excel files. Extract VBA Modules and Macros");

            rootCommand.Arguments.Add(filesArgument);
            rootCommand.Options.Add(extractOption);

            rootCommand.SetAction((ParseResult parseResult) => {

                FileInfo[] files = parseResult.GetValue(filesArgument);

                ExtractionTarget[] selectedTargets =
                    parseResult.GetValue(extractOption);

                if (selectedTargets == null ||
                    selectedTargets.Length == 0) {
                    selectedTargets = new ExtractionTarget[] {
                        ExtractionTarget.Modules
                    };
                }

                return InspectFiles(files, selectedTargets);
            });

            int result = rootCommand.Parse(args).Invoke();

            Console.Error.WriteLine(String.Format(
                "Status: {0}",
                result == 0 ? "Success" : "Error"));
        }
    }
}
