### Info

Replica of the [example](https://github.com/dotnet/AspNetCore.Docs/tree/main/aspnetcore/mvc/models/file-uploads/samples/9.x/FileManagerSample)

### Usage

```sh
curl -I http://$(docker-machine ip default):8080
```
response:
```text
HTTP/1.1 404 Not Found
Date: Sun, 20 Dec 2026 16:09:09 GMT
Server: Kestrel
```

container log:

```text
info: Microsoft.Hosting.Lifetime[14]
      Now listening on: http://[::]:8080
info: Microsoft.Hosting.Lifetime[0]
      Application started. Press Ctrl+C to shut down.
info: Microsoft.AspNetCore.Hosting.Diagnostics[1]
      Request starting HTTP/1.1 HEAD http://192.168.99.101:8080/ - - -
info: Microsoft.AspNetCore.Hosting.Diagnostics[2]
      Request finished HTTP/1.1 HEAD http://192.168.99.101:8080/ - 404 - - 56.5703ms
```
```sh
curl -I http://$(docker-machine ip default):8080/minimal/multipart
```
response:
```text
HTTP/1.1 405 Method Not Allowed
Date: Sun, 20 Dec 2026 16:13:30 GMT
Server: Kestrel
Allow: POST
```
container log:
```text
info: Microsoft.AspNetCore.Hosting.Diagnostics[1]
      Request starting HTTP/1.1 HEAD http://192.168.99.101:8080/minimal/multipart - - -
info: Microsoft.AspNetCore.Routing.EndpointMiddleware[0]
```
```sh
curl -X POST http://$(docker-machine ip default):8080/minimal/multipart -T README.md
```
response:
```
"The request does not contain valid multipart form data."
```
container log:

```
Microsoft.AspNetCore.Hosting.Diagnostics[1]
      Request starting HTTP/1.1 POST http://192.168.99.101:8080/minimal/multipart - - 112
info: Microsoft.AspNetCore.Routing.EndpointMiddleware[0]
      Executing endpoint 'HTTP: POST minimal/multipart'
info: Microsoft.AspNetCore.Http.Result.BadRequestObjectResult[1]
      Setting HTTP status code 400.
info: Microsoft.AspNetCore.Http.Result.BadRequestObjectResult[3]
      Writing value of type 'String' as Json.
info: Microsoft.AspNetCore.Routing.EndpointMiddleware[1]
      Executed endpoint 'HTTP: POST minimal/multipart'
info: Microsoft.AspNetCore.Hosting.Diagnostics[2]
      Request finished HTTP/1.1 POST http://192.168.99.101:8080/minimal/multipart - 400 - application/json;+charset=utf-8 59.9577ms
info: Microsoft.AspNetCore.Server.Kestrel[32]
      Connection id "0HNQUMEAB010S", Request id "0HNQUMEAB010S:00000001": the application completed without reading the entire request body.
```
```
curl -H "Content-Type: multipart/form-data" -X POST http://$(docker-machine ip default):8080/minimal/multipart -T README.md
```
response:
```text
"Missing boundary in multipart form data."
```
container log: nothing of interest

```
dd if=/dev/urandom of=test.bin bs=1K count=100
curl -H "Content-Type: multipart/form-data; boundary=xxxxxx" -X POST http://$(docker-machine ip default):8080/minimal/multipart -T test.bin
```

no response.
container log:
```
info: Microsoft.AspNetCore.Hosting.Diagnostics[1]
      Request starting HTTP/1.1 POST http://192.168.99.101:8080/minimal/multipart - multipart/form-data;+boundary=xxxxxx 102400
info: Microsoft.AspNetCore.Routing.EndpointMiddleware[0]
      Executing endpoint 'HTTP: POST minimal/multipart'
info: Microsoft.AspNetCore.Routing.EndpointMiddleware[1]
      Executed endpoint 'HTTP: POST minimal/multipart'
fail: Microsoft.AspNetCore.Server.Kestrel[13]
      Connection id "0HNQUMQBI7UB1", Request id "0HNQUMQBI7UB1:00000001": An unhandled exception was thrown by the application.
      System.IO.InvalidDataException: Multipart body length limit 16384 exceeded.
         at Microsoft.AspNetCore.WebUtilities.MultipartReaderStream.UpdatePosition(Int32 read)
         at Microsoft.AspNetCore.WebUtilities.MultipartReaderStream.ReadAsync(Memory`1 buffer, CancellationToken cancellationToken)
         at Microsoft.AspNetCore.WebUtilities.StreamHelperExtensions.DrainAsync(Stream stream, ArrayPool`1 bytePool, Nullable`1 limit, CancellationToken cancellationToken)
         at Microsoft.AspNetCore.WebUtilities.MultipartReader.ReadNextSectionAsync(CancellationToken cancellationToken)
         at FileManagerSample.Services.FileManagerService.SaveViaMultipartReaderAsync(String boundary, Stream contentStream, CancellationToken cancellationToken) in /source/App/Services/FileManagerService.cs:line 40
         at App.Program.<>c.<<Main>b__0_2>d.MoveNext() in /source/App/Program.cs:line 57
      --- End of stack trace from previous location ---
         at Microsoft.AspNetCore.Http.RequestDelegateFactory.ExecuteTaskResult[T](Task`1 task, HttpContext httpContext)
         at Microsoft.AspNetCore.Routing.EndpointMiddleware.<Invoke>g__AwaitRequestTask|7_0(Endpoint endpoint, Task requestTask, ILogger logger)
         at Microsoft.AspNetCore.Authorization.AuthorizationMiddleware.Invoke(HttpContext context)
         at Microsoft.AspNetCore.Authentication.AuthenticationMiddleware.Invoke(HttpContext context)
         at Microsoft.AspNetCore.Server.Kestrel.Core.Internal.Http.HttpProtocol.ProcessRequests[TContext](IHttpApplication`1 application)
info: Microsoft.AspNetCore.Hosting.Diagnostics[2]
      Request finished HTTP/1.1 POST http://192.168.99.101:8080/minimal/multipart - 500 0 - 201.6274ms
```

```sh
dd if=/dev/urandom of=test.bin bs=1K count=10
curl -H "Content-Type: multipart/form-data; boundary=xxxxxx" -X POST http://$(docker-machine ip default):8080/minimal/multipart -T test.bin
```

no response.
container log:
```
info: Microsoft.Hosting.Lifetime[14]
      Now listening on: http://[::]:8080
info: Microsoft.Hosting.Lifetime[0]
      Application started. Press Ctrl+C to shut down.
info: Microsoft.Hosting.Lifetime[0]
      Hosting environment: Production
info: Microsoft.Hosting.Lifetime[0]
      Content root path: /app
info: Microsoft.AspNetCore.Hosting.Diagnostics[1]
      Request starting HTTP/1.1 POST http://192.168.99.101:8080/minimal/multipart - multipart/form-data;+boundary=xxxxxx 10240
info: Microsoft.AspNetCore.Routing.EndpointMiddleware[0]
      Executing endpoint 'HTTP: POST minimal/multipart'
info: Microsoft.AspNetCore.Routing.EndpointMiddleware[1]
      Executed endpoint 'HTTP: POST minimal/multipart'
fail: Microsoft.AspNetCore.Server.Kestrel[13]
      Connection id "0HNQUMQS04J10", Request id "0HNQUMQS04J10:00000001": An unhandled exception was thrown by the application.
      System.IO.IOException: Unexpected end of Stream, the content may have already been read by another component.
         at Microsoft.AspNetCore.WebUtilities.MultipartReaderStream.ReadAsync(Memory`1 buffer, CancellationToken cancellationToken)
         at Microsoft.AspNetCore.WebUtilities.StreamHelperExtensions.DrainAsync(Stream stream, ArrayPool`1 bytePool, Nullable`1 limit, CancellationToken cancellationToken)
         at Microsoft.AspNetCore.WebUtilities.MultipartReader.ReadNextSectionAsync(CancellationToken cancellationToken)
         at FileManagerSample.Services.FileManagerService.SaveViaMultipartReaderAsync(String boundary, Stream contentStream, CancellationToken cancellationToken) in /source/App/Services/FileManagerService.cs:line 40
         at App.Program.<>c.<<Main>b__0_2>d.MoveNext() in /source/App/Program.cs:line 57
      --- End of stack trace from previous location ---
         at Microsoft.AspNetCore.Http.RequestDelegateFactory.ExecuteTaskResult[T](Task`1 task, HttpContext httpContext)
         at Microsoft.AspNetCore.Routing.EndpointMiddleware.<Invoke>g__AwaitRequestTask|7_0(Endpoint endpoint, Task requestTask, ILogger logger)
         at Microsoft.AspNetCore.Authorization.AuthorizationMiddleware.Invoke(HttpContext context)
         at Microsoft.AspNetCore.Authentication.AuthenticationMiddleware.Invoke(HttpContext context)
         at Microsoft.AspNetCore.Server.Kestrel.Core.Internal.Http.HttpProtocol.ProcessRequests[TContext](IHttpApplication`1 application)
info: Microsoft.AspNetCore.Hosting.Diagnostics[2]
      Request finished HTTP/1.1 POST http://192.168.99.101:8080/minimal/multipart - 500 0 - 203.3898ms

```
container log:
```text
info: Microsoft.Hosting.Lifetime[14]
      Now listening on: http://[::]:8080
info: Microsoft.Hosting.Lifetime[0]
      Application started. Press Ctrl+C to shut down.
info: Microsoft.Hosting.Lifetime[0]
      Hosting environment: Production
info: Microsoft.Hosting.Lifetime[0]
      Content root path: /app
info: Microsoft.AspNetCore.Hosting.Diagnostics[1]
      Request starting HTTP/1.1 POST http://192.168.99.101:8080/minimal/multipart - multipart/form-data;+boundary=xxxxxx;+boundary=------------------------b2a20e85253ff60f 10440
info: Microsoft.AspNetCore.Routing.EndpointMiddleware[0]
      Executing endpoint 'HTTP: POST minimal/multipart'
info: Microsoft.AspNetCore.Routing.EndpointMiddleware[1]
      Executed endpoint 'HTTP: POST minimal/multipart'
fail: Microsoft.AspNetCore.Server.Kestrel[13]
      Connection id "0HNQUN2RLNLR4", Request id "0HNQUN2RLNLR4:00000001": An unhandled exception was thrown by the application.
      System.IO.IOException: Unexpected end of Stream, the content may have already been read by another component.
         at Microsoft.AspNetCore.WebUtilities.MultipartReaderStream.ReadAsync(Memory`1 buffer, CancellationToken cancellationToken)
         at Microsoft.AspNetCore.WebUtilities.StreamHelperExtensions.DrainAsync(Stream stream, ArrayPool`1 bytePool, Nullable`1 limit, CancellationToken cancellationToken)
         at Microsoft.AspNetCore.WebUtilities.MultipartReader.ReadNextSectionAsync(CancellationToken cancellationToken)
         at FileManagerSample.Services.FileManagerService.SaveViaMultipartReaderAsync(String boundary, Stream contentStream, CancellationToken cancellationToken) in /source/App/Services/FileManagerService.cs:line 40
         at App.Program.<>c.<<Main>b__0_2>d.MoveNext() in /source/App/Program.cs:line 57
      --- End of stack trace from previous location ---
         at Microsoft.AspNetCore.Http.RequestDelegateFactory.ExecuteTaskResult[T](Task`1 task, HttpContext httpContext)
         at Microsoft.AspNetCore.Routing.EndpointMiddleware.<Invoke>g__AwaitRequestTask|7_0(Endpoint endpoint, Task requestTask, ILogger logger)
         at Microsoft.AspNetCore.Authorization.AuthorizationMiddleware.Invoke(HttpContext context)
         at Microsoft.AspNetCore.Authentication.AuthenticationMiddleware.Invoke(HttpContext context)
         at Microsoft.AspNetCore.Server.Kestrel.Core.Internal.Http.HttpProtocol.ProcessRequests[TContext](IHttpApplication`1 application)
info: Microsoft.AspNetCore.Hosting.Diagnostics[2]
      Request finished HTTP/1.1 POST http://192.168.99.101:8080/minimal/multipart - 500 0 - 193.1215ms
```

```sh
curl  -X POST http://$(docker-machine ip default):8080/minimal/multipart -F "
file=@test.bin
```
response:
```
"Saved file at /app/file-upload.dat"
```
console log:
```
info: Microsoft.AspNetCore.Hosting.Diagnostics[1]
      Request starting HTTP/1.1 POST http://192.168.99.101:8080/minimal/multipart - multipart/form-data;+boundary=------------------------45b20130d4c0c47b 10440
info: Microsoft.AspNetCore.Routing.EndpointMiddleware[0]
      Executing endpoint 'HTTP: POST minimal/multipart'
info: FileManagerSample.Services.FileManagerService[0]
      Processing file: test.bin
info: FileManagerSample.Services.FileManagerService[0]
      File upload completed (via multipart). Total bytes read: 10240 bytes.
info: Microsoft.AspNetCore.Http.Result.OkObjectResult[1]
      Setting HTTP status code 200.
info: Microsoft.AspNetCore.Http.Result.OkObjectResult[3]
      Writing value of type 'String' as Json.
info: Microsoft.AspNetCore.Routing.EndpointMiddleware[1]
      Executed endpoint 'HTTP: POST minimal/multipart'
info: Microsoft.AspNetCore.Hosting.Diagnostics[2]
      Request finished HTTP/1.1 POST http://192.168.99.101:8080/minimal/multipart - 200 - application/json;+charset=utf-8 80.7758ms
```
### Troubleshooting
```sh
dotnet App.dll
```
```text
You must install or update .NET to run this application.

App: /app/App.dll
Architecture: x64
Framework: 'Microsoft.AspNetCore.App', version '8.0.0' (x64)
.NET location: /usr/share/dotnet/

No frameworks were found.

Learn more:
https://aka.ms/dotnet/app-launch-failed
```

```
ls -1
```

```text
App
App.deps.json
App.dll
App.pdb
App.runtimeconfig.json
Microsoft.Extensions.DependencyModel.dll
Microsoft.OpenApi.dll
Serilog.AspNetCore.dll
Serilog.Enrichers.Environment.dll
Serilog.Exceptions.dll
Serilog.Extensions.Hosting.dll
Serilog.Extensions.Logging.dll
Serilog.Formatting.Compact.dll
Serilog.Settings.Configuration.dll
Serilog.Sinks.Async.dll
Serilog.Sinks.Console.dll
Serilog.Sinks.Debug.dll
Serilog.Sinks.File.dll
Serilog.Sinks.PeriodicBatching.dll
Serilog.Sinks.Seq.dll
Serilog.dll
Swashbuckle.AspNetCore.Swagger.dll
Swashbuckle.AspNetCore.SwaggerGen.dll
Swashbuckle.AspNetCore.SwaggerUI.dll
build.log
```

### See Also
 * [AspNetCore multipart upload file helper](https://github.com/chikien276/MultipartHelper)


