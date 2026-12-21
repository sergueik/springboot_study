### Info

Replica of the [example](https://github.com/dotnet/AspNetCore.Docs/tree/main/aspnetcore/mvc/models/file-uploads/samples/9.x/FileManagerSample)
put on  final .NET 8 release (8.0.34 on Alpine 3.24 frozen)

### Usage

```sh
docker pull mcr.microsoft.com/dotnet/sdk:8.0-alpine
docker pull mcr.microsoft.com/dotnet/aspnet:8.0-alpine-amd64
```
```sh
docker build --build-arg APP=App -t app -f Dockerfile.app .
```
```text
Step 1/17 : FROM mcr.microsoft.com/dotnet/sdk:8.0-alpine AS build
 ---> 5e56dd94b4c2
Step 2/17 : WORKDIR /source
 ---> Running in a9f5c55ae595
Removing intermediate container a9f5c55ae595
 ---> 7ed4957ff862
Step 3/17 : ARG APP=App
 ---> Running in 2e3b3d38b46e
Removing intermediate container 2e3b3d38b46e
 ---> 5b82e061680c
Step 4/17 : COPY example/${APP}/${APP}.csproj ./${APP}/${APP}.csproj
 ---> 3c09b7cebb3f
Step 5/17 : RUN dotnet restore ./${APP}/${APP}.csproj --runtime linux-musl-x64
 ---> Running in 2148265af859
  Determining projects to restore...
  Restored /source/App/App.csproj (in 22.4 sec).
Removing intermediate container 2148265af859
 ---> 1ac5ee561280
Step 6/17 : COPY example ./
 ---> c00cd3359129
Step 7/17 : WORKDIR /source/${APP}
 ---> Running in f90e7dd15d3e
Removing intermediate container f90e7dd15d3e
 ---> b1e0d9dbbb75
Step 8/17 : RUN dotnet build -c Release -o /app -v:minimal -clp:ShowCommandLine | tee /tmp/build.log 2>&1
 ---> Running in f37d260d7b66
  Determining projects to restore...
  All projects are up-to-date for restore.
  /usr/share/dotnet/dotnet exec "/usr/share/dotnet/sdk/8.0.428/Roslyn/bincore/csc.dll" /noconfig /unsafe- /checked- /nowarn:1701,1702,1701,1702 /fullpaths /nostdlib+ /errorreport:prompt /warn:8 /define:TRACE;RELEASE;NET;NET8_0;NETCOREAPP;NET5_0_OR_GREATER;NET6_0_OR_GREATER;NET7_0_OR_GREATER;NET8_0_OR_GREATER;NETCOREAPP1_0_OR_GREATER;NETCOREAPP1_1_OR_GREATER;NETCOREAPP2_0_OR_GREATER;NETCOREAPP2_1_OR_GREATER;NETCOREAPP2_2_OR_GREATER;NETCOREAPP3_0_OR_GREATER;NETCOREAPP3_1_OR_GREATER /highentropyva+ /nullable:enable /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Antiforgery.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Authentication.Abstractions.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Authentication.BearerToken.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Authentication.Cookies.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Authentication.Core.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Authentication.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Authentication.OAuth.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Authorization.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Authorization.Policy.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Components.Authorization.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Components.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Components.Endpoints.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Components.Forms.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Components.Server.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Components.Web.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Connections.Abstractions.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.CookiePolicy.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Cors.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Cryptography.Internal.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Cryptography.KeyDerivation.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.DataProtection.Abstractions.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.DataProtection.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.DataProtection.Extensions.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Diagnostics.Abstractions.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Diagnostics.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Diagnostics.HealthChecks.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.HostFiltering.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Hosting.Abstractions.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Hosting.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Hosting.Server.Abstractions.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Html.Abstractions.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Http.Abstractions.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Http.Connections.Common.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Http.Connections.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Http.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Http.Extensions.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Http.Features.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Http.Results.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.HttpLogging.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.HttpOverrides.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.HttpsPolicy.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Identity.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Localization.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Localization.Routing.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Metadata.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Mvc.Abstractions.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Mvc.ApiExplorer.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Mvc.Core.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Mvc.Cors.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Mvc.DataAnnotations.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Mvc.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Mvc.Formatters.Json.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Mvc.Formatters.Xml.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Mvc.Localization.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Mvc.Razor.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Mvc.RazorPages.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Mvc.TagHelpers.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Mvc.ViewFeatures.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.OutputCaching.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.RateLimiting.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Razor.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Razor.Runtime.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.RequestDecompression.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.ResponseCaching.Abstractions.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.ResponseCaching.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.ResponseCompression.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Rewrite.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Routing.Abstractions.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Routing.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Server.HttpSys.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Server.IIS.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Server.IISIntegration.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Server.Kestrel.Core.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Server.Kestrel.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Server.Kestrel.Transport.NamedPipes.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Server.Kestrel.Transport.Quic.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Server.Kestrel.Transport.Sockets.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.Session.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.SignalR.Common.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.SignalR.Core.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.SignalR.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.SignalR.Protocols.Json.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.StaticFiles.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.WebSockets.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.AspNetCore.WebUtilities.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/Microsoft.CSharp.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Caching.Abstractions.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Caching.Memory.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Configuration.Abstractions.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Configuration.Binder.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Configuration.CommandLine.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Configuration.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Configuration.EnvironmentVariables.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Configuration.FileExtensions.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Configuration.Ini.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Configuration.Json.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Configuration.KeyPerFile.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Configuration.UserSecrets.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Configuration.Xml.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.DependencyInjection.Abstractions.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.DependencyInjection.dll /reference:/root/.nuget/packages/microsoft.extensions.dependencymodel/3.0.0/lib/netstandard2.0/Microsoft.Extensions.DependencyModel.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Diagnostics.Abstractions.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Diagnostics.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Diagnostics.HealthChecks.Abstractions.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Diagnostics.HealthChecks.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Features.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.FileProviders.Abstractions.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.FileProviders.Composite.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.FileProviders.Embedded.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.FileProviders.Physical.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.FileSystemGlobbing.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Hosting.Abstractions.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Hosting.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Http.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Identity.Core.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Identity.Stores.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Localization.Abstractions.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Localization.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Logging.Abstractions.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Logging.Configuration.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Logging.Console.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Logging.Debug.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Logging.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Logging.EventLog.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Logging.EventSource.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Logging.TraceSource.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.ObjectPool.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Options.ConfigurationExtensions.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Options.DataAnnotations.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Options.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.Primitives.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Extensions.WebEncoders.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.JSInterop.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Net.Http.Headers.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/Microsoft.VisualBasic.Core.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/Microsoft.VisualBasic.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Win32.Primitives.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Win32.Registry.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/mscorlib.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/netstandard.dll /reference:/root/.nuget/packages/serilog.aspnetcore/6.1.0/lib/net5.0/Serilog.AspNetCore.dll /reference:/root/.nuget/packages/serilog/2.10.0/lib/netstandard2.1/Serilog.dll /reference:/root/.nuget/packages/serilog.extensions.hosting/5.0.1/lib/netstandard2.1/Serilog.Extensions.Hosting.dll /reference:/root/.nuget/packages/serilog.extensions.logging/3.1.0/lib/netstandard2.0/Serilog.Extensions.Logging.dll /reference:/root/.nuget/packages/serilog.formatting.compact/1.1.0/lib/netstandard2.0/Serilog.Formatting.Compact.dll /reference:/root/.nuget/packages/serilog.settings.configuration/3.4.0/lib/netstandard2.0/Serilog.Settings.Configuration.dll /reference:/root/.nuget/packages/serilog.sinks.console/4.1.0/lib/net5.0/Serilog.Sinks.Console.dll /reference:/root/.nuget/packages/serilog.sinks.debug/2.0.0/lib/netstandard2.1/Serilog.Sinks.Debug.dll /reference:/root/.nuget/packages/serilog.sinks.file/5.0.0/lib/net5.0/Serilog.Sinks.File.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.AppContext.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Buffers.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Collections.Concurrent.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Collections.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Collections.Immutable.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Collections.NonGeneric.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Collections.Specialized.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ComponentModel.Annotations.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ComponentModel.DataAnnotations.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ComponentModel.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ComponentModel.EventBasedAsync.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ComponentModel.Primitives.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ComponentModel.TypeConverter.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Configuration.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Console.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Core.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Data.Common.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Data.DataSetExtensions.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Data.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.Contracts.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.Debug.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.DiagnosticSource.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.EventLog.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.FileVersionInfo.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.Process.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.StackTrace.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.TextWriterTraceListener.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.Tools.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.TraceSource.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.Tracing.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Drawing.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Drawing.Primitives.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Dynamic.Runtime.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Formats.Asn1.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Formats.Tar.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Globalization.Calendars.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Globalization.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Globalization.Extensions.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.Compression.Brotli.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.Compression.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.Compression.FileSystem.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.Compression.ZipFile.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.FileSystem.AccessControl.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.FileSystem.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.FileSystem.DriveInfo.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.FileSystem.Primitives.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.FileSystem.Watcher.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.IsolatedStorage.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.MemoryMappedFiles.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/System.IO.Pipelines.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.Pipes.AccessControl.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.Pipes.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.UnmanagedMemoryStream.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Linq.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Linq.Expressions.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Linq.Parallel.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Linq.Queryable.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Memory.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Http.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Http.Json.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.HttpListener.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Mail.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.NameResolution.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.NetworkInformation.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Ping.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Primitives.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Quic.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Requests.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Security.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.ServicePoint.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Sockets.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.WebClient.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.WebHeaderCollection.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.WebProxy.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.WebSockets.Client.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.WebSockets.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Numerics.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Numerics.Vectors.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ObjectModel.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.DispatchProxy.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.Emit.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.Emit.ILGeneration.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.Emit.Lightweight.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.Extensions.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.Metadata.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.Primitives.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.TypeExtensions.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Resources.Reader.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Resources.ResourceManager.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Resources.Writer.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.CompilerServices.Unsafe.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.CompilerServices.VisualC.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Extensions.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Handles.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.InteropServices.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.InteropServices.JavaScript.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.InteropServices.RuntimeInformation.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Intrinsics.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Loader.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Numerics.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Serialization.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Serialization.Formatters.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Serialization.Json.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Serialization.Primitives.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Serialization.Xml.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.AccessControl.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Claims.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.Algorithms.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.Cng.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.Csp.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.Encoding.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.OpenSsl.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.Primitives.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.X509Certificates.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.Xml.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Principal.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Principal.Windows.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.SecureString.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ServiceModel.Web.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ServiceProcess.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Text.Encoding.CodePages.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Text.Encoding.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Text.Encoding.Extensions.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Text.Encodings.Web.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Text.Json.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Text.RegularExpressions.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Channels.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Overlapped.dll /reference:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0/System.Threading.RateLimiting.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Tasks.Dataflow.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Tasks.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Tasks.Extensions.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Tasks.Parallel.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Thread.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.ThreadPool.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Timer.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Transactions.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Transactions.Local.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ValueTuple.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Web.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Web.HttpUtility.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Windows.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.Linq.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.ReaderWriter.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.Serialization.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.XDocument.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.XmlDocument.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.XmlSerializer.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.XPath.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.XPath.XDocument.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/WindowsBase.dll /debug- /debug:portable /filealign:512 /optimize+ /out:obj/Release/net8.0/App.dll /refout:obj/Release/net8.0/refint/App.dll /target:exe /warnaserror- /utf8output /deterministic+ /langversion:12.0 /analyzerconfig:obj/Release/net8.0/App.GeneratedMSBuildEditorConfig.editorconfig /analyzerconfig:/usr/share/dotnet/sdk/8.0.428/Sdks/Microsoft.NET.Sdk/analyzers/build/config/analysislevel_8_default.globalconfig /analyzer:/usr/share/dotnet/sdk/8.0.428/Sdks/Microsoft.NET.Sdk/targets/../analyzers/Microsoft.CodeAnalysis.CSharp.NetAnalyzers.dll /analyzer:/usr/share/dotnet/sdk/8.0.428/Sdks/Microsoft.NET.Sdk/targets/../analyzers/Microsoft.CodeAnalysis.NetAnalyzers.dll /analyzer:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/analyzers/dotnet/cs/Microsoft.Interop.ComInterfaceGenerator.dll /analyzer:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/analyzers/dotnet/cs/Microsoft.Interop.JavaScript.JSImportGenerator.dll /analyzer:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/analyzers/dotnet/cs/Microsoft.Interop.LibraryImportGenerator.dll /analyzer:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/analyzers/dotnet/cs/Microsoft.Interop.SourceGeneration.dll /analyzer:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/analyzers/dotnet/cs/System.Text.Json.SourceGeneration.dll /analyzer:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/analyzers/dotnet/cs/System.Text.RegularExpressions.Generator.dll /analyzer:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/analyzers/dotnet/cs/Microsoft.AspNetCore.App.Analyzers.dll /analyzer:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/analyzers/dotnet/cs/Microsoft.AspNetCore.App.CodeFixes.dll /analyzer:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/analyzers/dotnet/cs/Microsoft.AspNetCore.Components.Analyzers.dll /analyzer:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/analyzers/dotnet/roslyn4.4/cs/Microsoft.Extensions.Logging.Generators.dll /analyzer:/usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/analyzers/dotnet/roslyn4.4/cs/Microsoft.Extensions.Options.SourceGeneration.dll Controllers/FileController.cs Program.cs Services/FileManagerService.cs obj/Release/net8.0/App.GlobalUsings.g.cs "obj/Release/net8.0/.NETCoreApp,Version=v8.0.AssemblyAttributes.cs" obj/Release/net8.0/App.AssemblyInfo.cs /warnaserror+:NU1605,SYSLIB0011
/source/App/Controllers/FileController.cs(52,42): warning CS1998: This async method lacks 'await' operators and will run synchronously. Consider using the 'await' operator to await non-blocking API calls, or 'await Task.Run(...)' to do CPU-bound work on a background thread. [/source/App/App.csproj]
  App -> /app/App.dll

Build succeeded.

/source/App/Controllers/FileController.cs(52,42): warning CS1998: This async method lacks 'await' operators and will run synchronously. Consider using the 'await' operator to await non-blocking API calls, or 'await Task.Run(...)' to do CPU-bound work on a background thread. [/source/App/App.csproj]
    1 Warning(s)
    0 Error(s)

Time Elapsed 00:00:11.07
Removing intermediate container f37d260d7b66
 ---> 408afdb3931e
Step 9/17 : RUN dotnet publish --no-self-contained --runtime linux-musl-x64   --configuration Release --output /app/linux-musl-x64   --no-restore
 ---> Running in 4a88bd1843a6
/source/App/Controllers/FileController.cs(52,42): warning CS1998: This async method lacks 'await' operators and will run synchronously. Consider using the 'await' operator to await non-blocking API calls, or 'await Task.Run(...)' to do CPU-bound work on a background thread. [/source/App/App.csproj]
  App -> /source/App/bin/Release/net8.0/linux-musl-x64/App.dll
  App -> /app/linux-musl-x64/
Removing intermediate container 4a88bd1843a6
 ---> f102b16b7254
Step 10/17 : RUN echo > /app/${APP}.runtimeconfig.json '{ "runtimeOptions": { "tfm": "net8.0", "frameworks": [{ "name": "Microsoft.NETCore.App", "version": "8.0.0" }, { "name": "Microsoft.AspNetCore.App", "version": "8.0.0" } ]} }'
 ---> Running in 682735856a9f
Removing intermediate container 682735856a9f
 ---> a1e7a1c51cf9
Step 11/17 : FROM mcr.microsoft.com/dotnet/aspnet:8.0-alpine-amd64 AS publish
 ---> daa8bf33d0f7
Step 12/17 : ARG APP=App
 ---> Running in 1606f0085481
Removing intermediate container 1606f0085481
 ---> 372692eb1d31
Step 13/17 : ENV APP=$APP
 ---> Running in e4b6e95ec0dd
Removing intermediate container e4b6e95ec0dd
 ---> 55261dff4830
Step 14/17 : WORKDIR /app
 ---> Running in 87195c763d21
Removing intermediate container 87195c763d21
 ---> 346e7c34718b
Step 15/17 : COPY --from=build /app .
 ---> dd021b54b110
Step 16/17 : COPY --from=build /tmp/build.log .
 ---> f2f66b2d9b46
Step 17/17 : CMD ["sh", "-c", "/app/${APP}"]
 ---> Running in a8e7a90bdae2
Removing intermediate container a8e7a90bdae2
 ---> d0c9460ab6ed
Successfully built d0c9460ab6ed
Successfully tagged app:latest
```

```sh
docker run --rm --name app -it -p 8080:8080 app
```
```text
[03:22:31 DBG][ ApplicatioName: "App" CustomProperty: "My Custom Property"] Hosting starting
[03:22:31 INF][ ApplicatioName: "App" CustomProperty: "My Custom Property"] Now listening on: http://[::]:8080
[03:22:31 DBG][ ApplicatioName: "App" CustomProperty: "My Custom Property"] Loaded hosting startup assembly App
[03:22:31 INF][ ApplicatioName: "App" CustomProperty: "My Custom Property"] Application started. Press Ctrl+C to shut down.
[03:22:31 INF][ ApplicatioName: "App" CustomProperty: "My Custom Property"] Hosting environment: Production
[03:22:31 INF][ ApplicatioName: "App" CustomProperty: "My Custom Property"] Content root path: /app
[03:22:31 DBG][ ApplicatioName: "App" CustomProperty: "My Custom Property"] Hosting started
```


```sh
dd if=/dev/urandom of=test.bin bs=1K count=10
curl -X POST http://$(docker-machine ip default):8080/controller/form?foo=bar -F "file=@test.bin"
```
response:
```text
Saved file at test.bin. The query argument: bar
```
container log:

```text
[04:39:37 DBG][ ApplicatioName: "App" CustomProperty: "My Custom Property"] Microsoft.AspNetCore.Mvc.ModelBinding.ParameterBinder Done attempting to bind parameter 'foo' of type 'System.String'.
[04:39:37 DBG][ ApplicatioName: "App" CustomProperty: "My Custom Property"] Microsoft.AspNetCore.Mvc.ModelBinding.ParameterBinder Attempting to validate the bound parameter 'foo' of type 'System.String' ...
[04:39:37 DBG][ ApplicatioName: "App" CustomProperty: "My Custom Property"] Microsoft.AspNetCore.Mvc.ModelBinding.ParameterBinder Done attempting to validate the bound parameter 'foo' of type 'System.String'.
[04:39:37 DBG][ ApplicatioName: "App" CustomProperty: "My Custom Property"] Microsoft.AspNetCore.Mvc.ModelBinding.ParameterBinder Attempting to bind parameter 'file' of type 'Microsoft.AspNetCore.Http.IFormFile' ...
[04:39:37 DBG][ ApplicatioName: "App" CustomProperty: "My Custom Property"] Microsoft.AspNetCore.Mvc.ModelBinding.Binders.FormFileModelBinder Attempting to bind parameter 'file' of type 'Microsoft.AspNetCore.Http.IFormFile' using the name '' in request data ...
[04:39:37 DBG][ ApplicatioName: "App" CustomProperty: "My Custom Property"] Microsoft.AspNetCore.Mvc.ModelBinding.Binders.FormFileModelBinder Done attempting to bind parameter 'file' of type 'Microsoft.AspNetCore.Http.IFormFile'.
[04:39:37 DBG][ ApplicatioName: "App" CustomProperty: "My Custom Property"] Microsoft.AspNetCore.Mvc.ModelBinding.ParameterBinder Done attempting to bind parameter 'file' of type 'Microsoft.AspNetCore.Http.IFormFile'.
[04:39:37 DBG][ ApplicatioName: "App" CustomProperty: "My Custom Property"] Microsoft.AspNetCore.Mvc.ModelBinding.ParameterBinder Attempting to validate the bound parameter 'file' of type 'Microsoft.AspNetCore.Http.IFormFile' ...
[04:39:37 DBG][ ApplicatioName: "App" CustomProperty: "My Custom Property"] Microsoft.AspNetCore.Mvc.ModelBinding.ParameterBinder Done attempting to validate the bound parameter 'file' of type 'Microsoft.AspNetCore.Http.IFormFile'.
[04:39:37 INF][ ApplicatioName: "App" CustomProperty: "My Custom Property"] FileManagerSample.Controllers.FileController Received form data: foo = bar, file = test.bin
[04:39:37 DBG][ ApplicatioName: "App" CustomProperty: "My Custom Property"] Microsoft.AspNetCore.Mvc.Infrastructure.DefaultOutputFormatterSelector List of registered output formatters, in the following order: ["Microsoft.AspNetCore.Mvc.Formatters.HttpNoContentOutputFormatter", "Microsoft.AspNetCore.Mvc.Formatters.StringOutputFormatter", "Microsoft.AspNetCore.Mvc.Formatters.StreamOutputFormatter", "Microsoft.AspNetCore.Mvc.Formatters.SystemTextJsonOutputFormatter"]
[04:39:37 DBG][ ApplicatioName: "App" CustomProperty: "My Custom Property"] Microsoft.AspNetCore.Mvc.Infrastructure.DefaultOutputFormatterSelector No information found on request to perform content negotiation.
[04:39:37 DBG][ ApplicatioName: "App" CustomProperty: "My Custom Property"] Microsoft.AspNetCore.Mvc.Infrastructure.DefaultOutputFormatterSelector Attempting to select an output formatter without using a content type as no explicit content types were specified for the response.
[04:39:37 DBG][ ApplicatioName: "App" CustomProperty: "My Custom Property"] Microsoft.AspNetCore.Mvc.Infrastructure.DefaultOutputFormatterSelector Attempting to select the first formatter in the output formatters list which can write the result.
[04:39:37 DBG][ ApplicatioName: "App" CustomProperty: "My Custom Property"] Microsoft.AspNetCore.Mvc.Infrastructure.DefaultOutputFormatterSelector Selected output formatter 'Microsoft.AspNetCore.Mvc.Formatters.StringOutputFormatter' and content type 'text/plain' to write the response.
[04:39:37 INF][ ApplicatioName: "App" CustomProperty: "My Custom Property"] Microsoft.AspNetCore.Mvc.Infrastructure.ObjectResultExecutor Executing OkObjectResult, writing value of type 'System.String'.
[04:39:37 INF][ ApplicatioName: "App" CustomProperty: "My Custom Property"] Microsoft.AspNetCore.Mvc.Infrastructure.ControllerActionInvoker Executed action FileManagerSample.Controllers.FileController.ReadForms (App) in 203.4989ms
[04:39:37 INF][ ApplicatioName: "App" CustomProperty: "My Custom Property"] Microsoft.AspNetCore.Routing.EndpointMiddleware Executed endpoint 'FileManagerSample.Controllers.FileController.ReadForms (App)'
[04:39:37 DBG][ ApplicatioName: "App" CustomProperty: "My Custom Property"] Microsoft.AspNetCore.Server.Kestrel.Connections Connection id "0HNQV3HLHMFNK" completed keep alive response.
[04:39:37 DBG][ ApplicatioName: "App" CustomProperty: "My Custom Property"] Microsoft.AspNetCore.Server.Kestrel.Transport.Sockets Connection id "0HNQV3HLHMFNK" received FIN.
[04:39:37 INF][ ApplicatioName: "App" CustomProperty: "My Custom Property"] Microsoft.AspNetCore.Hosting.Diagnostics Request finished HTTP/1.1 POST http://192.168.99.103:8080/controller/form?foo=bar - 200 null text/plain; charset=utf-8 440.1277ms
[04:39:37 DBG][ ApplicatioName: "App" CustomProperty: "My Custom Property"] Microsoft.AspNetCore.Server.Kestrel.Connections Connection id "0HNQV3HLHMFNK" disconnecting.
[04:39:37 DBG][ ApplicatioName: "App" CustomProperty: "My Custom Property"] Microsoft.AspNetCore.Server.Kestrel.Connections Connection id "0HNQV3HLHMFNK" stopped.
[04:39:37 DBG][ ApplicatioName: "App" CustomProperty: "My Custom Property"] Microsoft.AspNetCore.Server.Kestrel.Transport.Sockets Connection id "0HNQV3HLHMFNK" sending FIN because: "The Socket transport's send loop completed gracefully."

```

for browser driven testing use [multipart Java example](https://github.com/sergueik/springboot_study/tree/master/basic-multipart-upload)

![capture multi file upload](screenshots/capture-multiple-file-upload.png)


to preserve query arguments update `action` on the fly
```javascript
var form = document.querySelector('#uploadForm');
form.action = '/upload?foo=bar';
```

to extend form fields do
```sh
curl -X POST http://localhost:8080/upload \
  -F "files=@first.zip" \
  -F "files=@second.zip" \
  -F "applicationId=123" \
  -F "environment=dev"
```
```html
<form method="POST" action="/upload" enctype="multipart/form-data">
  <input type="file" name="files" multiple />
  <input type="text" name="applicationId" />
  <input type="text" name="environment" />
</form>
```
and change the controller argument signature to'
```c#
[HttpPost]
[Route("form")]
public async Task<IActionResult> ReadForms([FromForm] string foo, [FromForm] string bar, [FromForm] IFormFile file) {
  // Process files and foo, bar form fields
}
```

or even heavy

```c#
[HttpPost]
[Route("form")]
public async Task<IActionResult> ReadForms([FromForm] List<IFormFile> files,  [FromForm] FormData formData) {
  // Process files and metadata.Foo, metadata.Bar
}

public class FormData {
    public string Foo { get; set; }
    public string Bar { get; set; }
}
```
the existing HTML only needs additional named inputs - the ASP.NET Core will bind them automatically.

however the fiels may need to be named
```html
<input name="formData.Foo" />
<input name="formData.Bar" />
```

and not plain
```html
<input type="text" name="Foo" />
<input type="text" name="Bar" />
```

along with the

```html
<form method="POST" action="/controller/form" enctype="multipart/form-data">
    <input type="file" name="files" multiple />

    <button type="submit">Upload</button>
</form>
```


#### Compact Build

/reference:/root/.nuget/packages/serilog/2.10.0/lib/netstandard2.1/Serilog.dll 


```
curl -skLo ~/Downloads/serilog.aspnetcore.6.1.0.nupkg https://globalcdn.nuget.org/packages/serilog.aspnetcore.6.1.0.nupkg?packageVersion=6.1.0
curl -skLo ~/Downloads/serilog.sinks.console.4.1.0.nupkg https://globalcdn.nuget.org/packages/serilog.sinks.console.4.1.0.nupkg?packageVersion=4.1.0
curl -skLo ~/Downloads/serilog.sinks.file.5.0.0.nupkg https://globalcdn.nuget.org/packages/serilog.sinks.file.5.0.0.nupkg?packageVersion=5.0.0
curl -skLo ~/Downloads/serilog.sinks.debug.2.0.0.nupkg https://globalcdn.nuget.org/packages/serilog.sinks.debug.2.0.0.nupkg?packageVersion=2.0.0
curl -skLo ~/Downloads/serilog.settings.configuration.3.4.0.nupkg https://globalcdn.nuget.org/packages/serilog.settings.configuration.3.4.0.nupkg?packageVersion=3.4.0
curl -skLo ~/Downloads/serilog.formatting.compact.1.1.0.nupkg  https://globalcdn.nuget.org/packages/serilog.formatting.compact.1.1.0.nupkg?packageVersion=1.1.0
curl -skLo ~/Downloads/serilog.extensions.logging.11.0.1.nupkg https://globalcdn.nuget.org/packages/serilog.extensions.logging.11.0.1.nupkg?packageVersion=11.0.1
curl -skLo ~/Downloads/serilog.extensions.hosting.5.0.1.nupkg  https://globalcdn.nuget.org/packages/serilog.extensions.hosting.5.0.1.nupkg?packageVersion=5.0.1
curl -skLo ~/Downloads/serilog.2.10.0.nupkg  https://globalcdn.nuget.org/packages/serilog.2.10.0.nupkg?packageVersion=2.10.0
curl -skLo ~/Downloads/microsoft.extensions.dependencymodel.3.0.0.nupkg https://globalcdn.nuget.org/packages/microsoft.extensions.dependencymodel.3.0.0.nupkg?packageVersion=3.0.0
```


```sh
unzip -ql ~/Downloads/serilog.aspnetcore.6.1.0.nupkg
unzip -ql ~/Downloads/serilog.sinks.console.4.1.0.nupkg
unzip -ql ~/Downloads/serilog.sinks.file.5.0.0.nupkg
unzip -ql ~/Downloads/serilog.sinks.debug.2.0.0.nupkg
unzip -ql ~/Downloads/serilog.settings.configuration.3.4.0.nupkg
unzip -ql ~/Downloads/serilog.formatting.compact.1.1.0.nupkg
unzip -ql ~/Downloads/serilog.extensions.logging.11.0.1.nupkg
unzip -ql ~/Downloads/serilog.extensions.hosting.5.0.1.nupkg
unzip -ql ~/Downloads/serilog.2.10.0.nupkg
unzip -ql ~/Downloads/microsoft.extensions.dependencymodel.3.0.0.nupkg 
```

```sh
unzip -qj ~/Downloads/serilog.aspnetcore.6.1.0.nupkg lib/netstandard2.0/Serilog.AspNetCore.dll
unzip -qj ~/Downloads/serilog.sinks.console.4.1.0.nupkg lib/netstandard2.0/Serilog.Sinks.Console.dll
unzip -qj ~/Downloads/serilog.sinks.file.5.0.0.nupkg lib/netstandard2.0/Serilog.Sinks.File.dll
unzip -qj ~/Downloads/serilog.sinks.debug.2.0.0.nupkg lib/netstandard2.1/Serilog.Sinks.Debug.dll
unzip -qj ~/Downloads/serilog.settings.configuration.3.4.0.nupkg lib/netstandard2.0/Serilog.Settings.Configuration.dll
unzip -qj ~/Downloads/serilog.formatting.compact.1.1.0.nupkg lib/netstandard2.0/Serilog.Formatting.Compact.dll
unzip -qj ~/Downloads/serilog.extensions.logging.11.0.1.nupkg lib/netstandard2.1/Serilog.Extensions.Logging.dll
unzip -qj ~/Downloads/serilog.extensions.hosting.5.0.1.nupkg lib/netstandard2.1/Serilog.Extensions.Hosting.dll
unzip -qj ~/Downloads/serilog.2.10.0.nupkg lib/netstandard2.1/Serilog.dll
unzip -qj ~/Downloads/microsoft.extensions.dependencymodel.3.0.0.nupkg lib/netstandard2.0/Microsoft.Extensions.DependencyModel.dll
```

### Troubleshooting

```
Unhandled exception. System.IO.FileNotFoundException: Could not load file or assembly 'Microsoft.Extensions.Logging.Abstractions, Version=11.0.0.0, Culture=neutral, PublicKeyToken=adb9793829ddae60'. The system cannot find the file specified.

File name: 'Microsoft.Extensions.Logging.Abstractions, Version=11.0.0.0, Culture=neutral, PublicKeyToken=adb9793829ddae60'
   at Serilog.SerilogHostBuilderExtensions.<>c__DisplayClass3_1.<UseSerilog>b__3(IServiceProvider services)
```
### See Also

 * [AspNetCore multipart upload file helper](https://github.com/chikien276/MultipartHelper)

---
### Author
[Serguei Kouzmine](kouzmine_serguei@yahoo.com)



