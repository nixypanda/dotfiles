{
  config,
  homelab,
  lib,
  ...
}:
{
  age.secrets.calcoEnv = {
    file = ./secrets/calco.env.age;
    mode = "0440";
    owner = "calco";
    group = "calco";
  };
  age.secrets.calcoOpencodeApiKey = {
    file = ./secrets/calco-opencode-api-key.age;
    mode = "0400";
    owner = "calco";
    group = "calco";
  };
  # CalCo's MCP endpoint rejects Host headers not on its allowlist, and
  # Caddy preserves the incoming Host, so allow the tailnet authority. Setting
  # the variable replaces CalCo's loopback default, so keep loopback for
  # on-host debugging.
  systemd.services.calco-backend.environment.MCP_ALLOWED_HOSTS = lib.concatStringsSep "," [
    "${homelab.tailnetHost}:${toString homelab.services.calco.tailnet}"
    "localhost"
    "127.0.0.1"
    "[::1]"
  ];

  services.calco = {
    enable = true;
    port = homelab.services.calco.local;
    secretsFile = config.age.secrets.calcoEnv.path;
    database.engine = "sqlite";
    assistant = {
      enable = true;
      endpoint = "https://opencode.ai/inference/go/openai/v1/chat/completions";
      model = "deepseek-v4.1-flash";
      supportsImages = true;
      authentication = {
        kind = "bearer";
        apiKeyFile = config.age.secrets.calcoOpencodeApiKey.path;
      };
    };
  };
}
