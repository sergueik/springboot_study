FROM mcr.microsoft.com/dotnet/sdk:8.0-alpine AS build
WORKDIR /source
ARG APP=App
COPY example/${APP}/${APP}.csproj ./${APP}/${APP}.csproj
RUN dotnet restore ./${APP}/${APP}.csproj --runtime linux-musl-x64
COPY example ./
WORKDIR /source/${APP}
RUN dotnet build -c Release -o /app -v:minimal -clp:ShowCommandLine | tee /tmp/build.log 2>&1

RUN dotnet publish --no-self-contained --runtime linux-musl-x64 \
  --configuration Release --output /app/linux-musl-x64 \
  --no-restore
RUN echo > /app/${APP}.runtimeconfig.json '{ "runtimeOptions": { "tfm": "net8.0", "frameworks": [{ "name": "Microsoft.NETCore.App", "version": "8.0.0" }, { "name": "Microsoft.AspNetCore.App", "version": "8.0.0" } ]} }'

FROM mcr.microsoft.com/dotnet/aspnet:8.0-alpine-amd64 AS runtime
ARG APP=App
ENV APP=$APP
WORKDIR /app
COPY --from=build /app .
COPY --from=build /tmp/build.log .

CMD ["sh", "-c", "/app/${APP}"]
