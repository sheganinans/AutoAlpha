FROM mcr.microsoft.com/dotnet/runtime:8.0 AS base
WORKDIR /app

FROM mcr.microsoft.com/dotnet/sdk:8.0 AS build
WORKDIR /src
COPY ["AutoAlphaBenchmark/AutoAlphaBenchmark.fsproj", "AutoAlphaBenchmark/"]
RUN dotnet restore "AutoAlphaBenchmark/AutoAlphaBenchmark.fsproj"
COPY . .
WORKDIR "/src/AutoAlphaBenchmark"
RUN dotnet build "AutoAlphaBenchmark.fsproj" -c Release -o /app/build

FROM build AS publish
RUN dotnet publish "AutoAlphaBenchmark.fsproj" -c Release -o /app/publish /p:UseAppHost=false

FROM base AS final
WORKDIR /app
COPY --from=publish /app/publish .
ENTRYPOINT ["dotnet", "AutoAlphaBenchmark.dll"]
