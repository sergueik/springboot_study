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
using System.Security.Cryptography;

namespace FileManagerSample.Controllers {
    [ApiController]
    [Route("controller")]
    public class FileController : ControllerBase {
        public const int BufferSize = 16 * 1024 * 1024;
        public const string UploadFilePath = "file-upload.dat";

        private readonly ILogger<FileController> logger;
        private readonly FileManagerService fileManager;

        public FileController(ILogger<FileController> logger, FileManagerService fileManager) {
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
        public async Task<IActionResult> ReadForms( [FromQuery] string foo, [FromForm] IFormFile file) {
            if (!Request.HasFormContentType)
                return BadRequest("Invalid request content type");

            if (file == null || file.Length == 0)
                return BadRequest("Missing or empty file");

            this.logger.LogInformation( "Received form data: foo = {Foo}, file = {FileName}", foo, file.FileName);

            string uploadDirectory = Path.Combine( Path.GetTempPath(), "uploads");

            Directory.CreateDirectory(uploadDirectory);

            string filePath = Path.Combine(
                uploadDirectory, Path.GetFileName(file.FileName));

            using (var stream = new FileStream( filePath, FileMode.Create))
                await file.CopyToAsync(stream);

            this.logger.LogInformation(
                "Saved uploaded file to {FilePath}", filePath);

            return Ok(String.Format("Saved file at {0} {1}", filePath, getFileMd5(filePath)));

        }


        static string getFileMd5(string filePath) {
            using FileStream stream = System.IO.File.OpenRead(filePath);
            byte[] hashBytes = MD5.HashData(stream);
            return Convert.ToHexString(hashBytes).ToLowerInvariant();
        }
    }
}
