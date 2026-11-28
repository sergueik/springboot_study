FROM mcr.microsoft.com/dotnet/sdk:8.0-alpine AS build-shared
WORKDIR /source
ARG RID=linux-musl-x64 
COPY ["./shared/shared.csproj", "./shared/"]
RUN dotnet restore "./shared/shared.csproj" -r $RID
ADD ["/shared/", "./shared/"]
WORKDIR /source/shared
RUN dotnet publish -c release -o /app/shared -r $RID --self-contained false --no-restore

FROM mcr.microsoft.com/dotnet/sdk:8.0-alpine AS build-app
# NOTE: need to repeat ARG after FROM
ARG RID=linux-musl-x64 
WORKDIR /source
COPY ["app/app.csproj", "./app/"]
RUN dotnet restore "./app/app.csproj" -r $RID
ADD app ./app/
COPY --from=build-shared /app/shared ./shared
WORKDIR /source/app

RUN dotnet publish "./app.csproj" -c release -o /app/service -r $RID --self-contained false --no-restore

FROM mcr.microsoft.com/dotnet/aspnet:8.0-alpine-amd64
WORKDIR /app
COPY --from=build-app /app/service .
ENTRYPOINT ["dotnet", "/app/app.dll"]
# ENTRYPOINT ["./app"]
