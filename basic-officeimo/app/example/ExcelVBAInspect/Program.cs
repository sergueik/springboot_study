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

    private static ExtractionTarget[] targets = (ExtractionTarget[])Enum.GetValues(typeof(ExtractionTarget));
    private static Dictionary<string, List<string>> results = new Dictionary<string, List<string>> {};
    private static List<string> logs = new List<string>();

    private static readonly string name = Assembly.GetExecutingAssembly().GetName().Name;

    public static int InspectFiles(FileInfo[] files, ExtractionTarget[] targets) {

      logs.Add(String.Format(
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
              logs.Add(String.Format(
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
          logs.Add(String.Format(
            "Failed to inspect {0}: {1}",
            file.FullName,
            e.Message));
          exitCode = 1;
        }
      }

      return exitCode;
    }

    public static int InspectDocument( ExcelDocument source, ExtractionTarget[] targets) {

			foreach (ExtractionTarget target in targets ) {
				results.Add(target.ToString(), new List<string>());
			}

      if (targets.Contains(ExtractionTarget.Modules)) {

        // https://github.com/EvotecIT/OfficeIMO/blob/master/OfficeIMO.Excel/ExcelDocument.VbaSource.cs
        // https://github.com/EvotecIT/OfficeIMO/blob/master/OfficeIMO.Core/Documents/Vba/OfficeVbaProject.cs

        OfficeVbaProjectInfo info = source.InspectVbaProject();

        logs.Add(String.Format( "Opened {0}: {1}", info.PartUri, String.Join(",", info.ModuleNames)));

        OfficeVbaProject project = source.ReadVbaProject();

        List<OfficeVbaModule> modules = project.Modules.Where(module => module.Kind == OfficeVbaModuleKind.Document).ToList();

        if (modules.Count > 0)
          foreach (OfficeVbaModule module in modules)
            results["Modules"].Add(module.Source ?? "source not available");
      }

      if (targets.Contains(ExtractionTarget.Macros)) {

        byte[] macros = source.ExtractMacros();

        if (macros != null)
          results["Macros"].Add(String.Format( "Macros: {0}", Encoding.ASCII.GetString(macros)));
      }

      return 0;
    }

    public static void Main(string[] args) {

      // https://learn.microsoft.com/en-us/dotnet/api/system.io.fileinfo

      Argument<FileInfo[]> filesArgument = new Argument<FileInfo[]>("files") {
        Arity = ArgumentArity.OneOrMore,
        Description = "Excel files to examine"
      };

      Option<ExtractionTarget[]> extractOption =
        new Option<ExtractionTarget[]>("--extract") {
          Arity = ArgumentArity.ZeroOrMore,
          Description =
            "Content to extract. Accepted values: " +
            String.Join(",", targets.Select(element => element.ToString()).ToArray())
        };

      RootCommand rootCommand = new RootCommand("Examine Excel files");

      rootCommand.Arguments.Add(filesArgument);
      rootCommand.Options.Add(extractOption);

      rootCommand.SetAction((ParseResult parseResult) => {

        FileInfo[] files = parseResult.GetValue(filesArgument);

        ExtractionTarget[] selectedTargets = parseResult.GetValue(extractOption);

        if (selectedTargets == null ||
          selectedTargets.Length == 0) {
          selectedTargets = new ExtractionTarget[] {
            ExtractionTarget.Modules
          };
        }

        return InspectFiles(files, selectedTargets);
      });

      int result = rootCommand.Parse(args).Invoke();
			Logger.writeProcessLogs(logs);
			Logger.writeResults(results, targets.Select(element => element.ToString()).ToList().ToArray());

      Logger.Log(String.Format( "Status: {0}", result == 0 ? "Success" : "Error"));
    }
  }
}
