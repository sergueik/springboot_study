using FileManagerSample.Services;
using Microsoft.Extensions.Logging;
using Microsoft.AspNetCore.Http.Features;
using Microsoft.AspNetCore.Mvc;
using Microsoft.Net.Http.Headers;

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
        public async Task<IActionResult> ReadForms() {
            if (!Request.HasFormContentType)
                return BadRequest("invalid request content type");

            var cancellationToken = HttpContext.RequestAborted;
            var formFeature = Request.HttpContext.Features.GetRequiredFeature<IFormFeature>();
            await formFeature.ReadFormAsync(cancellationToken);

            var filePath = Request.Form.Files.First().FileName;
            return Ok("Saved file at " + filePath);
        }
    }
}
