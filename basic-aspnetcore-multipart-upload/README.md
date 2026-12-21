### Info

Replica of the [example](https://github.com/dotnet/AspNetCore.Docs/tree/main/aspnetcore/mvc/models/file-uploads/samples/9.x/FileManagerSample)
put on  final .NET 8 release (8.0.34 on Alpine 3.24 frozen)
### Usage
```
docker pull mcr.microsoft.com/dotnet/sdk:8.0-alpine
docker pull mcr.microsoft.com/dotnet/aspnet:8.0-alpine-amd64
```
```sh
docker build --build-arg APP=App -t app -f Dockerfile.app .
```
```text
Sending build context to Docker daemon  10.53MB
Step 1/20 : FROM mcr.microsoft.com/dotnet/sdk:8.0-alpine AS build
 ---> 5e56dd94b4c2
Step 2/20 : WORKDIR /source
 ---> Using cache
 ---> c2f65016abdc
Step 3/20 : ARG APP=App
 ---> Using cache
 ---> c6768cd7ea74
Step 4/20 : COPY example/${APP}/${APP}.csproj ./${APP}/${APP}.csproj
 ---> Using cache
 ---> 24ec71c54ffa
Step 5/20 : RUN dotnet restore ./${APP}/${APP}.csproj --runtime linux-musl-x64
 ---> Using cache
 ---> 3bdc6745bb35
Step 6/20 : COPY example ./
 ---> Using cache
 ---> ee588d521a39
Step 7/20 : WORKDIR /source/${APP}
 ---> Using cache
 ---> 8138a38d5b3f
Step 8/20 : RUN dotnet build -v:minimal -clp:ShowCommandLine > /tmp/build.log 2>&1
 ---> Running in 097cc9570787
Removing intermediate container 097cc9570787
 ---> 6a5842e31142
Step 9/20 : RUN dotnet build -c Release -o /app
 ---> Running in 04734da530ec
  Determining projects to restore...
  All projects are up-to-date for restore.
  App -> /app/App.dll

Build succeeded.
    0 Warning(s)
    0 Error(s)

Time Elapsed 00:00:11.68
Removing intermediate container 04734da530ec
 ---> 826915b7fb26
Step 10/20 : RUN dotnet publish --no-self-contained --runtime linux-musl-x64   --configuration Release --output /app/linux-musl-x64   --no-restore
 ---> Running in 9a425a71ce76
  App -> /source/App/bin/Release/net8.0/linux-musl-x64/App.dll
  App -> /app/linux-musl-x64/
Removing intermediate container 9a425a71ce76
 ---> af6d2a7bf0e7
Step 11/20 : RUN echo > /app/${APP}.runtimeconfig.json '{ "runtimeOptions": { "tfm": "net8.0", "frameworks": [{ "name": "Microsoft.NETCore.App", "version": "8.0.0" }, { "name": "Microsoft.AspNetCore.App", "version": "8.0.0" } ]} }'
 ---> Running in 3d5a29379ca1
Removing intermediate container 3d5a29379ca1
 ---> af7700298730
Step 12/20 : RUN ls -1 /app
 ---> Running in fa7a714bc6e1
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
linux-musl-x64
Removing intermediate container fa7a714bc6e1
 ---> c146cd8ec444
Step 13/20 : FROM mcr.microsoft.com/dotnet/aspnet:8.0-alpine-amd64 AS publish
 ---> daa8bf33d0f7
Step 14/20 : ARG APP=App
 ---> Using cache
 ---> fa31fa107b24
Step 15/20 : ENV APP=$APP
 ---> Using cache
 ---> 7cfdd6bc2757
Step 16/20 : WORKDIR /app
 ---> Using cache
 ---> 3f7472ebd492
Step 17/20 : COPY --from=build /app .
 ---> Using cache
 ---> 1d831b4b0a70
Step 18/20 : COPY --from=build /tmp/build.log .
 ---> 5c1e9e32b9ce
Step 19/20 : ENTRYPOINT ["sh", "-c", "/app/${APP} \"$@\"", "--"]
 ---> Running in b9f0fa2ed52f
Removing intermediate container b9f0fa2ed52f
 ---> 7c80a581eed9
Step 20/20 : CMD ["--help"]
 ---> Running in 8095e8f4437c
Removing intermediate container 8095e8f4437c
 ---> 170648887dbb
Successfully built 170648887dbb
Successfully tagged app:latest
```

```sh
docker run --rm --name app -it -p 8080:8080 app
```
```text
info: Microsoft.Hosting.Lifetime[14]
      Now listening on: http://[::]:8080
info: Microsoft.Hosting.Lifetime[0]
      Application started. Press Ctrl+C to shut down.
info: Microsoft.Hosting.Lifetime[0]
      Hosting environment: Production
info: Microsoft.Hosting.Lifetime[0]
      Content root path: /app
```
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
```sh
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
curl  -X POST http://$(docker-machine ip default):8080/minimal/multipart -F "file=@test.bin
```
response:
```
"Saved file at /app/file-upload.dat"
```
container log:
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
parameter binding through ASP.NET Core's endpoint/model-binding infrastructure:

```sh
curl  -X POST http://$(docker-machine ip default):8080/controller/form?foo=bar -F "file=@test.bin"
```
response:
```text
Saved file at test.bin

```
container log:

```
[02:09:42 INF][ ApplicatioName: "App" CustomProperty: "My Custom Property"] Received form data: foo = bar, file = test.bin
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

if trying to create an image while Visual Studio is running:
```sh
docker build --build-arg APP=App -t app -f Dockerfile.app .
```
```log
time="2026-12-20T13:00:07-05:00" level=error msg="Can't add file \\\\?\\C:\\developer\\sergueik\\springboot_study\\basic-aspnetcore-multipart-upload\\example\\.vs\\basic-aspnetcore-multipart-upload\\FileContentIndex\\c4ddb2ee-5716-4435-9053-273668a4479e.vsidx to tar: open \\\\?\\C:\\developer\\sergueik\\springboot_study\\basic-aspnetcore-multipart-upload\\example\\.vs\\basic-aspnetcore-multipart-upload\\FileContentIndex\\c4ddb2ee-5716-4435-9053-273668a4479e.vsidx: The process cannot access the file because it is being used by another process."
time="2026-12-20T13:00:07-05:00" level=error msg="Can't add file \\\\?\\C:\\developer\\sergueik\\springboot_study\\basic-aspnetcore-multipart-upload\\example\\.vs\\basic-aspnetcore-multipart-upload\\v18 to tar: archive/tar: missed writing 26441 bytes"
... truncated: more of the kind possible
time="2026-12-20T13:00:18-05:00" level=error msg="Can't close tar writer: archive/tar: missed writing 26441 bytes"
Sending build context to Docker daemon  25.09kB
Error response from daemon: Error processing tar file(exit status 1): unexpected EOF

```


### See Also
 * [AspNetCore multipart upload file helper](https://github.com/chikien276/MultipartHelper)


