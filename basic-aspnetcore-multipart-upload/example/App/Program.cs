using System;
using System.Threading;
using System.Linq;
using FileManagerSample.Services;
using Microsoft.AspNetCore.Http.Features;
using Microsoft.AspNetCore;
using Microsoft.AspNetCore.Hosting;
using Microsoft.AspNetCore.Http;
using Microsoft.Net.Http.Headers;
using Microsoft.AspNetCore.Builder;
using Microsoft.Extensions.DependencyInjection;
// using Serilog;

namespace App {

    public class Program {
        public static void Main(string[] args) {
            var builder = WebApplication.CreateBuilder(args);
            // NOTE: error CS8805: Program using top-level statements must be an executable 
            builder.Services.AddSingleton<FileManagerService>();

            builder.WebHost.ConfigureKestrel(options => {
                options.Limits.MaxRequestBodySize = 6L * 1024 * 1024; // 6 MB
                options.Limits.KeepAliveTimeout = TimeSpan.FromMinutes(10);
                options.Limits.RequestHeadersTimeout = TimeSpan.FromMinutes(10);
            });
// TODO: error CS1660: Cannot convert lambda expression to type 'IConfiguration' because it is not a delegate type
          //  builder.Services.Configure<FormOptions>(options => {
          //      options.MultipartBodyLengthLimit = 10L * 1024 * 1024 ; // 10 MB
          //  });
            builder.Services.AddControllers();
	    /*
            builder.Host.UseSerilog((ctx, loggerConfiguration) =>  {
                loggerConfiguration
                    .ReadFrom.Configuration(ctx.Configuration)
                    .Enrich.FromLogContext()
                    .Enrich.WithProperty("ApplicationName", typeof(Program).Assembly.GetName().Name)
                    .Enrich.WithProperty("Environment", ctx.HostingEnvironment)
                .Enrich.WithProperty("CustomProperty", "My Custom Property")
                    .WriteTo.Console(outputTemplate: @"[{Timestamp:HH:mm:ss} {Level:u3}][ ApplicatioName: ""{ApplicationName}"" CustomProperty: ""{CustomProperty}""] {SourceContext} {Message:lj} {NewLine}{Exception}")
                    .MinimumLevel.Debug();

#if DEBUG
                loggerConfiguration.Enrich.WithProperty("DebuggerAttached", Debugger.IsAttached);
#endif
            });
	    */
            builder.Services.AddLogging();

            var app = builder.Build();
            app.MapControllers();

            app.MapPost("minimal/multipart", async (FileManagerService fileManager, HttpRequest request, CancellationToken cancellationToken) => {
                if (!request.ContentType?.StartsWith("multipart/form-data") ?? true)
                    return Results.BadRequest("The request does not contain valid multipart form data.");

                var boundary = HeaderUtilities.RemoveQuotes(MediaTypeHeaderValue.Parse(request.ContentType).Boundary).Value;
                if (string.IsNullOrWhiteSpace(boundary))
                    return Results.BadRequest("Missing boundary in multipart form data.");

                var filePath = await fileManager.SaveViaMultipartReaderAsync(boundary, request.Body, cancellationToken);
                return Results.Ok("Saved file at " + filePath);
            });

            // unused
            app.MapPost("minimal/pipe", async (FileManagerService fileManager, HttpRequest request, CancellationToken cancellationToken) => {
                if (!request.HasFormContentType)
                    return Results.BadRequest("The request does not contain a valid form.");

                var filePath = await fileManager.SaveViaPipeReaderAsync(request.BodyReader, cancellationToken);
                return Results.Ok("Saved payload at " + filePath);
            });

            app.MapPost("minimal/form", async (HttpRequest request, CancellationToken cancellationToken) => {
                if (!request.HasFormContentType)
                    return Results.BadRequest("The request does not contain a valid form.");

                var formFeature = request.HttpContext.Features.GetRequiredFeature<IFormFeature>();
                await formFeature.ReadFormAsync(cancellationToken);

                var filePath = request.Form.Files.First().FileName;
                return Results.Ok("Saved file at " + filePath);
            });

            app.Run();
        }
    }
}
