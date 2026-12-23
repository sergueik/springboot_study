FROM mcr.microsoft.com/dotnet/sdk:8.0-alpine AS build
WORKDIR /source
ARG APP=AccessVBAInspect
COPY example/${APP}/App.csproj example/${APP}/${APP}.slnx ./${APP}/
RUN dotnet restore ./${APP}/App.csproj --runtime linux-musl-x64
COPY example ./
WORKDIR /source/${APP}
# do not 'tee' - too much output
RUN dotnet build -v:diag -clp:ShowCommandLine > /tmp/build.log 2>&1
# the log will be 5 MB
RUN dotnet build -c Release -o /app

# make a release build
RUN dotnet publish --no-self-contained --runtime linux-musl-x64 \
  --configuration Release --output /app/linux-musl-x64 \
  --no-restore
FROM mcr.microsoft.com/dotnet/runtime:8.0-alpine AS publish
WORKDIR /app
COPY --from=build /app .
COPY --from=build /tmp/build.log .

ENTRYPOINT ["sh", "-c", "dotnet /app/${APP}.dll \"$@\"", "--"]
CMD ["--help"]
