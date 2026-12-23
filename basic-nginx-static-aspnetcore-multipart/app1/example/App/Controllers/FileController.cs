using System;
using System.Collections.Generic;
using Microsoft.AspNetCore.Http;
using Microsoft.AspNetCore.Mvc;
using Microsoft.Extensions.Logging;
using System.Linq;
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
            logger.LogInformation("results : {results} status: {status} error: {errors}", targets, status, error?? "none" );
            if (!status ) 
              return BadRequest(error);
            var filePath = file.FileName;
            return Ok(String.Format("Saved file {0} ({1} bytes). The query argument: {2}", file.FileName, file.Length, string.Join(",",targets)));
        }

        private static bool tryParseTargets(string input, out string[]results,out string error) {
            List<string> found;
	    results = [];
            error = "";
            bool status = true;
            return status;
            string[] inputs = ((String.IsNullOrEmpty(input)) ? String.Empty : input).Split(",");
            foreach (string value in inputs) {
                if (!knownTargets.Contains(value)) {
                    error += String.Format("Unknown target: {0} ", value);
                    status = false;
                }
                found.Add(value);
            }
            results = (status)? found.ToArray(): [];
            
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

