global using System.Threading.Tasks;

using App;
using Microsoft.AspNetCore.Http;
using Microsoft.AspNetCore.Mvc;
using Microsoft.Extensions.Logging;
using System;
using System.Collections.Generic;
using System.Linq;
using System.IO;
using System.Security.Cryptography;

using AccessVBAInspect;
namespace FileManagerSample.Controllers {
  [ApiController]
  [Route("controller")]
  public class FileController : ControllerBase {

    private readonly ILogger<FileController> logger;

    public FileController(ILogger<FileController> logger) {
      this.logger = logger;
    }
 
    [HttpPost]
    [Route("form")]
    public async Task<IActionResult> ReadForms([FromForm] IFormFile file, [FromQuery] string extract = "Modules", [FromQuery] bool logs = false) {
      AccessVBAInspect.Program.ExtractionTarget[]targets ;
      try {
        targets = AccessVBAInspect.Program.ParseExtractionTargets(extract);
      } catch (ArgumentException e) {
        return BadRequest(e.ToString());
      }
      if (!Request.HasFormContentType)
        return BadRequest("Invalid request content type");

      if (file == null || file.Length == 0)
        return BadRequest("Missing or empty file");

      this.logger.LogInformation( "Received form data: extract = {targets}, file = {FileName}", String.Join(",", new List<AccessVBAInspect.Program.ExtractionTarget> (targets).Select(element => element.ToString()).ToList().ToArray()), file.FileName);

      string uploadDirectory = Path.Combine( Path.GetTempPath(), "uploads");

      Directory.CreateDirectory(uploadDirectory);

      string filePath = Path.Combine(uploadDirectory, Path.GetFileName(file.FileName));

      using (var stream = new FileStream( filePath, FileMode.Create))
        await file.CopyToAsync(stream);

      this.logger.LogInformation( "Saved file at {filePath} {md5}", filePath, getFileMd5(filePath) );
        AccessVBAInspect.Program program = new AccessVBAInspect.Program();

      FileInfo[] files = new FileInfo[] { new FileInfo(filePath) };
      bool status = program.InspectFiles(files, targets) == 0;
      logger.LogInformation("execute {class} filePath: {filePath} results: {results} status: {status}", program, filePath, targets, (status ? "Success" : "Error"));
      Dictionary<string, object> response = new Dictionary<string, object>();
      response["logs"] = program.Logs;
      response["results"] = program.Results;
      response["status"] = status;
      return Ok(response);
    }

    static string getFileMd5(string filePath) {
        using FileStream stream = System.IO.File.OpenRead(filePath);
        byte[] hashBytes = MD5.HashData(stream);
        return Convert.ToHexString(hashBytes).ToLowerInvariant();
    }

    [HttpGet]
    [Route("listFiles")]
    public IActionResult ListFiles() {
        return Content("directory listing (currently unused)", "text/plain");
    }
  }
}

