### Info

this directory contains an [example of using multi stage build](https://qna.habr.com/q/1348210?e=14409710#clarification_1876590) to reduce built time of aspnetcore microservices placed into separate containers but featuring the common shared library

The original problem arise with the Docker-unfriendly shared library direcrory layout produced by Visual Studio

For application code is based on the  [exampleapp](https://github.com/omerasaf01/AspNetCoreDockerExample)

### Usage

```sh
docker pull mcr.microsoft.com/dotnet/sdk:8.0-alpine
docker pull mcr.microsoft.com/dotnet/aspnet:8.0-alpine-amd64
```
```sh
IMAGE=basic-aspnetcore-shared
docker build -t $IMAGE -f Dockerfile .
```
* inspect the application directory

```sh
NAME=basic-aspnetcore-shared
docker run --rm --name $NAME  -p 8000:8080 --entrypoint sh -it $IMAGE
```
in the container
```sh
pwd
```
```text
/app
```
```sh
ls -1
```

```text
Microsoft.OpenApi.dll
Swashbuckle.AspNetCore.Swagger.dll
Swashbuckle.AspNetCore.SwaggerGen.dll
Swashbuckle.AspNetCore.SwaggerUI.dll
app
app.deps.json
app.dll
app.pdb
app.runtimeconfig.json
appsettings.Development.json
appsettings.json
shared.dll
shared.pdb
```
* run the application without leaving the container

```sh
dotnet app.dll
```
this will print to console (runs in foreground)

```text
warn: Microsoft.AspNetCore.Hosting.Diagnostics[15]
      Overriding HTTP_PORTS '8080' and HTTPS_PORTS ''. Binding to values defined by URLS instead 'http://localhost:8080'.info: Microsoft.Hosting.Lifetime[14]
      Now listening on: http://[::]:8080
info: Microsoft.Hosting.Lifetime[0]
      Application started. Press Ctrl+C to shut down.
info: Microsoft.Hosting.Lifetime[0]
      Hosting environment: Production
info: Microsoft.Hosting.Lifetime[0]
      Content root path: /app
```

and on the host will observe port `8000` LISTEN:
```sh
netstat -ant| grep LISTEN |grep 8000
```
> NOTE: if run on Docker Toolbox will need
```
docker-machine ssh
```
first
```text
tcp        0      0 0.0.0.0:8000            0.0.0.0:*               LISTEN
tcp6       0      0 :::8000                 :::*                    LISTEN
```

```sh
sudo netstat -antp| grep LISTEN |grep 8000
```
```text
tcp        0      0 :::8000                 :::*                    LISTEN      4666/docker-proxy
```

> NOTE: if configuration `appsettings.json` includes HTTPS:

```json
{
  "Logging": {
    "LogLevel": {
      "Default": "Information",
      "Microsoft.AspNetCore": "Warning"
    }
  },
  "Urls": "http://localhost:8080;https://localhost:8443",
  "AllowedHosts": "*"
}

```
then launch will likely terminate with:
```text

warn: Microsoft.AspNetCore.Hosting.Diagnostics[15]
      Overriding HTTP_PORTS '8080' and HTTPS_PORTS ''. Binding to values defined by URLS instead 'http://localhost:8080;https://localhost:8443'.
fail: Microsoft.Extensions.Hosting.Internal.Host[11]
      Hosting failed to start
      System.InvalidOperationException: Unable to configure HTTPS endpoint. No server certificate was specified, and the default developer certificate could not be found or is out of date.
      To generate a developer certificate run 'dotnet dev-certs https'. To trust the certificate (Windows and macOS only) run 'dotnet dev-certs https --trust'.
      For more information on configuring HTTPS see https://go.microsoft.com/fwlink/?linkid=848054.
      
   at Microsoft.AspNetCore.Hosting.ListenOptionsHttpsExtensions.UseHttps(ListenOptions listenOptions, Action`1 configureOptions)
   at Microsoft.AspNetCore.Server.Kestrel.Core.Internal.AddressBinder.AddressesStrategy.BindAsync(AddressBindContext context, CancellationToken cancellationToken)
   at Microsoft.AspNetCore.Server.Kestrel.Core.Internal.AddressBinder.BindAsync(ListenOptions[] listenOptions, AddressBindContext context, Func`2 useHttps, CancellationToken cancellationToken)
   at Microsoft.AspNetCore.Server.Kestrel.Core.KestrelServerImpl.BindAsync(CancellationToken cancellationToken)
   at Microsoft.AspNetCore.Server.Kestrel.Core.KestrelServerImpl.StartAsync[TContext](IHttpApplication`1 application, CancellationToken cancellationToken)
   at Microsoft.AspNetCore.Hosting.GenericWebHostService.StartAsync(CancellationToken cancellationToken)
   at Microsoft.Extensions.Hosting.Internal.Host.<StartAsync>b__15_1(IHostedService service, CancellationToken token)
   at Microsoft.Extensions.Hosting.Internal.Host.ForeachService[T](IEnumerable`1 services, CancellationToken token, Boolean concurrent, Boolean abortOnFirstException, List`1 exceptions, Func`3 operation)
   at Microsoft.Extensions.Hosting.Internal.Host.StartAsync(CancellationToken cancellationToken)
   at Microsoft.Extensions.Hosting.HostingAbstractionsHostExtensions.RunAsync(IHost host, CancellationToken token)
   at Microsoft.Extensions.Hosting.HostingAbstractionsHostExtensions.RunAsync(IHost host, CancellationToken token)
   at Microsoft.Extensions.Hosting.HostingAbstractionsHostExtensions.Run(IHost host)
   at Program.<Main>$(String[] args) in /source/app/Program.cs:line 25
Aborted (core dumped)
      
```
override with

```sh
NAME=basic-aspnetcore-shared
docker run -e ASPNETCORE_URLS="http://*:8080" --rm --name $NAME  -p 8000:8080 --entrypoint sh -it $IMAGE
```
will re rejected

```sh
curl -H 'Content-type: application/json' -XPOST http://localhost:8000/api/user -d '{"username":"alexander"}'
```
or 
```sh
curl -H 'Content-type: application/json' -XPOST http://$(docker-machine ip):8000/api/user -d '{"username":"alexander"}'
```
```json
{"statu":"Succes"}

```
indicating the service code is operating

alternatiely

### See Also

  * https://stackoverflow.com/questions/40108106/reference-external-dll-in-net-core-project
  * https://docs.docker.com/build/building/multi-stage/
  * https://github.com/lazarofl/docker-multistage-aspnetcore (multi stage with test included)
---
### Author
[Serguei Kouzmine](kouzmine_serguei@yahoo.com)
