FROM mcr.microsoft.com/dotnet/runtime:8.0 AS base
WORKDIR /app

FROM mcr.microsoft.com/dotnet/sdk:8.0 AS build
WORKDIR /src
COPY ["AutoAlphaTest/AutoAlphaTest.fsproj", "AutoAlphaTest/"]
RUN dotnet restore "AutoAlphaTest/AutoAlphaTest.fsproj"
COPY . .
WORKDIR "/src/AutoAlphaTest"
RUN dotnet build "AutoAlphaTest.fsproj" -c Release -o /app/build

FROM build AS publish
RUN dotnet publish "AutoAlphaTest.fsproj" -c Release -o /app/publish /p:UseAppHost=false

FROM base AS final
WORKDIR /app
COPY --from=publish /app/publish .
ENTRYPOINT ["dotnet", "AutoAlphaTest.dll"]
