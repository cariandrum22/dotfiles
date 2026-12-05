# This file is automatically updated by the update-vscode-insiders workflow
rec {
  version = "1.150.0";
  commit = "0c612946931942497360d5b93f469aad99dcc113";
  url = {
    aarch64-darwin = "https://vscode.download.prss.microsoft.com/dbazure/download/insider/${commit}/VSCode-darwin-arm64.zip";
    x86_64-linux = "https://vscode.download.prss.microsoft.com/dbazure/download/insider/${commit}/code-insider-x64-1796405668.tar.gz";
  };
  sha256 = {
    aarch64-darwin = "0rj3ikkxx67gqas56ydbgnc7agj2nl8biadghckrzd75q6spdax9";
    x86_64-linux = "1vfglg1d8rszjhi55m584bvidn7zxl0i5wq0smg7qvvycix7vyhq";
  };
}
