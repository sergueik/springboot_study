global using System.IO;
global using System.Threading.Tasks;
using System;
using System.Threading;
using Microsoft.Extensions.Logging;
using System.IO.Pipelines;
using Microsoft.AspNetCore.WebUtilities;
using Microsoft.Net.Http.Headers;
// using Serilog.Context;
using System.Linq;

namespace FileManagerSample.Services {
    public class FileManagerService {
        private const int BufferSize = 16 * 1024 * 1024;
        private const string UploadFilePath = "file-upload.dat";
        private readonly ILogger<FileManagerService> logger;

        public FileManagerService(ILogger<FileManagerService> logger){
            this.logger = logger;
        }

        public async Task<string> SaveViaMultipartReaderAsync(string boundary, Stream contentStream, CancellationToken cancellationToken) {
            string targetFilePath = Path.Combine(Directory.GetCurrentDirectory(), UploadFilePath);
            CheckAndRemoveLocalFile(targetFilePath);

            using FileStream outputFileStream = new FileStream(
                path: targetFilePath,
                mode: FileMode.Create,
                access: FileAccess.Write,
                share: FileShare.None,
                bufferSize: BufferSize,
                useAsync: true);

            var reader = new MultipartReader(boundary, contentStream);
            MultipartSection? section;
            long totalBytesRead = 0;

            // Process each section in the multipart body
            while ((section = await reader.ReadNextSectionAsync(cancellationToken)) != null) {
                // Check if the section is a file
                var contentDisposition = section.GetContentDispositionHeader();
                if (contentDisposition != null && contentDisposition.IsFileDisposition()) {
                    this.logger.LogInformation(String.Format("Processing file: {0}", contentDisposition.FileName.Value));

                    // Write the file content to the target file
                    await section.Body.CopyToAsync(outputFileStream, cancellationToken);
                    totalBytesRead += section.Body.Length;
                } else if (contentDisposition != null && contentDisposition.IsFormDisposition()) {
                    // Handle metadata (form fields)
                    string key = contentDisposition.Name.Value!;
                    using var streamReader = new StreamReader(section.Body);
                    string value = await streamReader.ReadToEndAsync(cancellationToken);
                    this.logger.LogInformation(String.Format("Received metadata: {0} = 1}",key,value));
                }
            }

            // using (LogContext.PushProperty("CustomProperty", "multipart"))
              this.logger.LogInformation( "Upload completed: {Bytes} bytes.", totalBytesRead);
            return targetFilePath;
        }

        private void CheckAndRemoveLocalFile(string filePath) {
            if (File.Exists(filePath)) {
                File.Delete(filePath);
                this.logger.LogDebug(String.Format("Removed existing output file: {0}", filePath));
            }
        }
        public async Task<string?> SaveViaPipeReaderAsync(PipeReader contentReader, CancellationToken cancellationToken) {
            string targetFilePath = Path.Combine(Directory.GetCurrentDirectory(), UploadFilePath);
            CheckAndRemoveLocalFile(targetFilePath);
            long totalBytesRead = 0;

            using FileStream outputFileStream = new FileStream(
                path: targetFilePath,
                mode: FileMode.OpenOrCreate,
                access: FileAccess.Write,
                share: FileShare.None,
                bufferSize: BufferSize,
                useAsync: true);

            while (true) {
                var readResult = await contentReader.ReadAsync();
                var buffer = readResult.Buffer;

                foreach (var memory in buffer) {
                    await outputFileStream.WriteAsync(memory);
                    totalBytesRead += memory.Length;
                }
                contentReader.AdvanceTo(buffer.End);

                if (readResult.IsCompleted)
                    break;
            }
            // using (LogContext.PushProperty("CustomProperty", "pipeReader"))
              this.logger.LogInformation( "Upload completed: {Bytes} bytes.", totalBytesRead);
            return targetFilePath;
        }
    }
}
