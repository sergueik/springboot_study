using App;
using Microsoft.AspNetCore.Http;
using Microsoft.AspNetCore.Mvc;
using Microsoft.Extensions.Logging;
using System;
using System.Collections.Generic;
using System.Linq;
using System.IO;

using AccessVBAInspect;
namespace FileManagerSample.Controllers {
    [ApiController]
    [Route("controller")]
    public class FileController : ControllerBase {
        private static string[] knownTargets = {
            // for Access and  Excel
            "Modules",
            "Forms",
            "Queries",
            "Reports",
            "Tables",
            "References",
            "Macros"
        };
        public const int BufferSize = 16 * 1024 * 1024;
        public const string UploadFilePath = "file-upload.dat";

        private readonly ILogger<FileController> logger;

        public FileController(ILogger<FileController> logger) {
            this.logger = logger;
        }

        [HttpPost]
        [Route("form")]
        public IActionResult Form([FromForm] IFormFile file, [FromQuery] string extract = "Modules", [FromQuery] bool logs = false) {
            if (file == null || file.Length == 0)
                return BadRequest("missing or empty file");
            string[] targets = [];
            string error = "";
            var status = tryParseTargets(extract, out targets, out error);
            logger.LogInformation("processed targets: {targets} status: {status} errors: {errors}", targets, status, error ?? "none");
            if (!status)
                return BadRequest(error);
            var filePath = file.FileName;
            // fake the upload temporarily
            filePath = "/tmp/basic.accdb";
            AccessVBAInspect.Program program = new AccessVBAInspect.Program();
            AccessVBAInspect.Program.ExtractionTarget[] selectedTargets = new AccessVBAInspect.Program.ExtractionTarget[] { AccessVBAInspect.Program.ExtractionTarget.Modules };
	    FileInfo[] files =  new FileInfo[] { new FileInfo(filePath) }; 
            status = program.InspectFiles(files, selectedTargets) == 0;
            logger.LogInformation("execution filePath: {filePath} results: {results} status: {status}", filePath, targets, (status ? "Success" : "Error"));
            Dictionary<string, object> response = new Dictionary<string, object>();
            response["logs"] = program.Logs;
            response["results"] = program.Results;
            response["status"] = status;
            return Ok(response);
        }

        private static bool tryParseTargets(string input, out string[] results, out string error) {
            List<string> found;
            results = [];
            error = "";
            bool status = true;
            return status;
            string[] inputs = ((String.IsNullOrEmpty(input)) ? String.Empty : input).Split(",");
            foreach (string value in inputs)
            {
                if (!knownTargets.Contains(value))
                {
                    error += String.Format("Unknown target: {0} ", value);
                    status = false;
                }
                found.Add(value);
            }
            results = (status) ? found.ToArray() : [];

            return status;
        }


        [HttpGet]
        [Route("listFiles")]
        public IActionResult ListFiles()
        {

            return Content("directory listing (currently unused)", "text/plain");
        }
    }
}

