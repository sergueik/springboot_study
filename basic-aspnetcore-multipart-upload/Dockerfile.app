FROM mcr.microsoft.com/dotnet/sdk:8.0-alpine AS build
WORKDIR /source
ARG APP=App
COPY example/${APP}/${APP}.csproj ./${APP}/${APP}.csproj
RUN dotnet restore ./${APP}/${APP}.csproj --runtime linux-musl-x64
COPY example ./
WORKDIR /source/${APP}
# do not 'tee' - excessively verbose output
RUN dotnet build -v:minimal -clp:ShowCommandLine |tee /tmp/build.log 2>&1
# the log will be 5 MB
RUN dotnet build -c Release -o /app

# make a release build
RUN dotnet publish --no-self-contained --runtime linux-musl-x64 \
  --configuration Release --output /app/linux-musl-x64 \
  --no-restore
RUN echo > /app/${APP}.runtimeconfig.json '{ "runtimeOptions": { "tfm": "net8.0", "frameworks": [{ "name": "Microsoft.NETCore.App", "version": "8.0.0" }, { "name": "Microsoft.AspNetCore.App", "version": "8.0.0" } ]} }'
RUN ls -1 /app
FROM mcr.microsoft.com/dotnet/aspnet:8.0-alpine-amd64 AS publish
ARG APP=App
# FROM mcr.microsoft.com/dotnet/runtime:8.0-alpine AS publish
WORKDIR /app
COPY --from=build /app .
COPY --from=build /tmp/build.log .

ENTRYPOINT ["sh", "-c", "dotnet /app/${APP}.dll \"$@\"", "--"]
CMD ["--help"]
