using System;
using System.Collections.Generic;
using Microsoft.AspNetCore.Http;
using Microsoft.AspNetCore.Mvc;
using Microsoft.Extensions.Logging;
using System.Linq;

namespace FileManagerSample.Controllers {
    [ApiController]
    [Route("controller")]
    public class FileController : ControllerBase {
        private static string[] ExtractionTargets = {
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

            var filePath = file.FileName;
            return Ok(String.Format("Saved file {0} ({1} bytes) . The query argument: {2}", file.FileName, file.Length, extract));
        }

        [HttpGet]
        [Route("listFiles")]
        public IActionResult ListFiles()
        {

            return Content("directory listing", "text/plain");
        }
    }
}

