FROM mcr.microsoft.com/dotnet/sdk:8.0-alpine AS build
WORKDIR /source
COPY example/App/App.csproj ./App/App.csproj
ADD example/App/ ./


RUN cd /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/ && cp \
  System.Data.dll \
  System.dll \
  System.Threading.Tasks.dll \
  System.Runtime.dll \
  System.IO.dll \
  System.ComponentModel.dll \
  System.Console.dll \
  System.Collections.dll \
  System.Memory.dll \
  System.Linq.dll \
  System.Threading.dll \
  mscorlib.dll \
  netstandard.dll \
  /source

RUN cd /usr/share/dotnet/packs/Microsoft.AspNetCore.App.Ref/8.0.34/ref/net8.0 && cp \
  Microsoft.AspNetCore.dll \
  Microsoft.AspNetCore.Http.dll \
  Microsoft.AspNetCore.Http.Abstractions.dll \
  Microsoft.Net.Http.Headers.dll \
  Microsoft.AspNetCore.Http.Features.dll \
  Microsoft.AspNetCore.Hosting.dll \
  Microsoft.AspNetCore.Hosting.Abstractions.dll \
  Microsoft.Extensions.Configuration.Abstractions.dll \
  Microsoft.Extensions.Configuration.Binder.dll \
  Microsoft.Extensions.Options.ConfigurationExtensions.dll \
  Microsoft.Extensions.Hosting.Abstractions.dll \
  Microsoft.Extensions.DependencyInjection.dll \
  Microsoft.Extensions.DependencyInjection.Abstractions.dll \
  Microsoft.Extensions.Hosting.dll \
  Microsoft.Extensions.Logging.dll \
  Microsoft.Extensions.Features.dll \
  Microsoft.Extensions.Logging.Abstractions.dll \
  Microsoft.Extensions.Primitives.dll \
  System.IO.Pipelines.dll \
  Microsoft.AspNetCore.Http.Results.dll \
  Microsoft.AspNetCore.Mvc.dll \
  Microsoft.AspNetCore.Mvc.Abstractions.dll \
  Microsoft.AspNetCore.Mvc.Core.dll \
  Microsoft.AspNetCore.Routing.dll \
  Microsoft.AspNetCore.WebUtilities.dll \
  Microsoft.AspNetCore.Server.Kestrel.dll \
  Microsoft.AspNetCore.Server.Kestrel.Core.dll \
  /source

ADD Serilog.AspNetCore.dll Serilog.Sinks.Console.dll Serilog.Sinks.File.dll Serilog.Sinks.Debug.dll Serilog.Settings.Configuration.dll Serilog.Formatting.Compact.dll Serilog.Extensions.Logging.dll Serilog.Extensions.Hosting.dll Serilog.dll Microsoft.Extensions.DependencyModel.dll ./

RUN /usr/share/dotnet/dotnet exec "/usr/share/dotnet/sdk/8.0.428/Roslyn/bincore/csc.dll" \
  /noconfig /nowarn:1701,1702,1701,1702 /nostdlib+ /errorreport:prompt /warn:8 \
  /reference:mscorlib.dll \
  /reference:netstandard.dll \
  /reference:System.Runtime.dll \
  /reference:System.Threading.Tasks.dll \
  /reference:System.dll \
  /reference:System.IO.dll \
  /reference:System.Memory.dll \ 
  /reference:System.Console.dll \
  /reference:System.Collections.dll \
  /reference:System.ComponentModel.dll \
  /reference:System.Linq.dll \
  /reference:System.Threading.dll \
  /reference:System.Data.dll \
  /reference:Microsoft.AspNetCore.WebUtilities.dll \
  /reference:Microsoft.AspNetCore.Mvc.dll \
  /reference:Microsoft.AspNetCore.Mvc.Abstractions.dll \
  /reference:Microsoft.AspNetCore.Mvc.Core.dll \
  /reference:Microsoft.Extensions.Configuration.Abstractions.dll \
  /reference:Microsoft.Extensions.Configuration.Binder.dll \
  /reference:Microsoft.Extensions.Options.ConfigurationExtensions.dll \
  /reference:Microsoft.Extensions.DependencyModel.dll \
  /reference:Microsoft.Extensions.Hosting.dll \
  /reference:Microsoft.Extensions.Logging.dll \
  /reference:Microsoft.Extensions.Logging.Abstractions.dll \
  /reference:Microsoft.Extensions.Primitives.dll \
  /reference:System.IO.Pipelines.dll \
  /reference:Microsoft.AspNetCore.Server.Kestrel.Core.dll \
  /reference:Microsoft.AspNetCore.Server.Kestrel.dll \
  /reference:Microsoft.Extensions.DependencyInjection.dll \
  /reference:Microsoft.Extensions.DependencyInjection.Abstractions.dll \
  /reference:Microsoft.AspNetCore.Hosting.dll \
  /reference:Microsoft.AspNetCore.Hosting.Abstractions.dll \
  /reference:Microsoft.Extensions.Hosting.Abstractions.dll \
  /reference:Microsoft.Extensions.Features.dll \
  /reference:Microsoft.AspNetCore.dll \
  /reference:Microsoft.AspNetCore.Http.dll \
  /reference:Microsoft.AspNetCore.Http.Abstractions.dll \
  /reference:Microsoft.AspNetCore.Http.Results.dll \
  /reference:Microsoft.Net.Http.Headers.dll \
  /reference:Microsoft.AspNetCore.Http.Features.dll  \
  /reference:Serilog.AspNetCore.dll \
  /reference:Microsoft.AspNetCore.Routing.dll \
  /reference:Serilog.Sinks.Console.dll \
  /reference:Serilog.Sinks.File.dll \
  /reference:Serilog.Sinks.Debug.dll \
  /reference:Serilog.Settings.Configuration.dll \
  /reference:Serilog.dll \
  /reference:Serilog.Extensions.Hosting.dll  \
  /reference:Serilog.Extensions.Logging.dll  \
  /reference:Serilog.Formatting.Compact.dll \
  /debug+ /debug:portable /filealign:512 /optimize- /out:App.dll /target:exe /warnaserror- /utf8output /langversion:12.0 \
  Program.cs Controllers/FileController.cs Services/FileManagerService.cs

RUN ls

# NOTE: examine the obj/Release/net8.0/App.GlobalUsings.g.cs

FROM mcr.microsoft.com/dotnet/aspnet:8.0-alpine-amd64 AS runtime
WORKDIR /app
COPY --from=build /source .
RUN echo > /app/App.runtimeconfig.json '{ "runtimeOptions": { "tfm": "net8.0", "frameworks": [{ "name": "Microsoft.NETCore.App", "version": "8.0.0" }, { "name": "Microsoft.AspNetCore.App", "version": "8.0.0" } ]} }'
# COPY --from=build /tmp/build.log .
CMD ["sh", "-c", "dotnet /app/App.dll"]
