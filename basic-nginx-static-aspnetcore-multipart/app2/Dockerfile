FROM mcr.microsoft.com/dotnet/sdk:8.0-alpine AS build
USER root
WORKDIR /source
ARG APP=AccessVBAInspect
COPY example/${APP}/App.csproj example/${APP}/${APP}.slnx ./${APP}/
COPY example/${APP}/*.cs ./

RUN cd /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0 && cp \
 mscorlib.dll  \
 System.Collections.dll  \
 System.Console.dll  \
 System.dll  \
 System.IO.dll  \
 System.IO.FileSystem.dll  \
 System.Linq.dll  \
 System.Reflection.dll  \
 System.Runtime.dll /source

ADD OfficeIMO.Access.dll OfficeIMO.Core.dll System.CommandLine.dll System.IO.Packaging.dll ./

RUN /usr/share/dotnet/dotnet exec "/usr/share/dotnet/sdk/8.0.428/Roslyn/bincore/csc.dll" /noconfig /nowarn:1701,1702,1701,1702 /nostdlib+ /errorreport:prompt /warn:8 /reference:OfficeIMO.Access.dll /reference:OfficeIMO.Core.dll /reference:System.Collections.dll /reference:System.CommandLine.dll /reference:System.Console.dll /reference:System.dll /reference:System.IO.dll /reference:System.IO.FileSystem.dll /reference:System.Linq.dll /reference:System.IO.Packaging.dll /reference:System.Reflection.dll /reference:System.Runtime.dll /debug+ /debug:portable /filealign:512 /optimize- /out:/tmp/${APP}.dll /target:exe /warnaserror- /utf8output /langversion:12.0 Program.cs Logger.cs Launcher.cs || true
RUN test -f /tmp/${APP}.dll || (echo /tmp/${APP}.dll is miissing && exit 1)
RUN cp /tmp/${APP}.dll ./
RUN echo > ${APP}.runtimeconfig.json '{ "runtimeOptions": { "tfm": "net8.0", "framework": { "name": "Microsoft.NETCore.App", "version": "8.0.0" } } }'

FROM mcr.microsoft.com/dotnet/runtime:8.0-alpine AS runtime
ARG APP=AccessVBAInspect
ENV APP=${APP}

WORKDIR /app

COPY --from=build /source/${APP}.dll /source/${APP}.runtimeconfig.json /source/OfficeIMO.Access.dll /source/OfficeIMO.Core.dll /source/System.CommandLine.dll /source/System.IO.Packaging.dll ./

CMD sleep infinity
