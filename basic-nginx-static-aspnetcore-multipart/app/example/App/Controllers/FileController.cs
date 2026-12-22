global using System.IO;
global using System.Threading.Tasks;

using System;
using System.Threading;
using FileManagerSample.Services;
using Microsoft.Extensions.Logging;
using Microsoft.AspNetCore.Http;
using Microsoft.AspNetCore.Http.Features;
using Microsoft.AspNetCore.Mvc;
using Microsoft.Net.Http.Headers;
using System.Linq;

namespace FileManagerSample.Controllers {
    [ApiController]
    [Route("controller")]
    public class FileController : ControllerBase {
        public const int BufferSize = 16 * 1024 * 1024;
        public const string UploadFilePath = "file-upload.dat";

        private readonly ILogger<FileController> logger;
        private readonly FileManagerService fileManager;

        public FileController(  ILogger<FileController> logger, FileManagerService fileManager) {
            this.logger = logger;
            this.fileManager = fileManager;
        }

        [HttpPost]
        [Route("multipart")]
        public async Task<IActionResult> UploadMultipartReader() {
            if (!Request.ContentType?.StartsWith("multipart/form-data") ?? true)
                return BadRequest("expect multipart form data content type");

            var boundary = HeaderUtilities.RemoveQuotes(MediaTypeHeaderValue.Parse(Request.ContentType).Boundary).Value;
            if (string.IsNullOrWhiteSpace(boundary))
                return BadRequest("Missing multipart form data boundary");

            var cancellationToken = HttpContext.RequestAborted;
            var filePath = await this.fileManager.SaveViaMultipartReaderAsync(boundary, Request.Body, cancellationToken);
            return Ok("Saved file at " + filePath);
        }

        // unused
        [HttpPost]
        [Route("pipe")]
        public async Task<IActionResult> UploadPipeReader() {
            if (!Request.HasFormContentType)
                 return BadRequest("invalid request content type");
 
            var cancellationToken = HttpContext.RequestAborted;
            var filePath = await this.fileManager.SaveViaPipeReaderAsync(Request.BodyReader, cancellationToken);
            return Ok("Saved file at " + filePath);
        }

        [HttpPost]
        [Route("form")]
        public async Task<IActionResult> ReadForms([FromQuery] string foo,  [FromForm] IFormFile file) {
            if (!Request.HasFormContentType)
                return BadRequest("invalid request content type");
            this.logger.LogInformation("Received form data: foo = {Foo}, file = {FileName}", foo, file.FileName);
            var cancellationToken = HttpContext.RequestAborted;
	    // NOTE: warning CS1998: This async method lacks 'await' operators and will run synchronously. Consider using the 'await' operator to await non-blocking API calls, or 'await Task.Run(...)' to do CPU-bound work on a background thread.
            // redundant
            // var formFeature = Request.HttpContext.Features.GetRequiredFeature<IFormFeature>();
            // await formFeature.ReadFormAsync(cancellationToken);

            // var filePath = Request.Form.Files.First().FileName;
            if (file == null || file.Length == 0)
                return BadRequest("missing or empty file");
            var filePath = file.FileName;
            return Ok(String.Format("Saved file at {0}. The query argument: {1}" , filePath, foo));
        }
[HttpGet]
[Route("listFiles")]
public IActionResult ListFiles()
{
            string targetFilePath = Path.Combine(Directory.GetCurrentDirectory(), UploadFilePath);
    string listing =ListDirectoryFiles(targetFilePath /*fileManager.GetUploadDir()*/);

    logger.LogInformation("Listing: {Listing}", listing);

    return Content(listing, "text/plain");
}
public string ListDirectoryFiles(string uploadDir)
{
    if (!Directory.Exists(uploadDir))
        return "";

    string[] entries = Directory.GetFileSystemEntries(uploadDir);

    return String.Join(Environment.NewLine,
        Array.ConvertAll(entries, Path.GetFileName));
}
    }
}
