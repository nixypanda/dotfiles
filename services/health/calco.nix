{
  config,
  homelab,
  lib,
  ...
}:
{
  homelab.backups.calco = {
    label = "CalCo";
    order = 10;
    sqlite = [
      {
        file = "/var/lib/calco/calco.db";
        user = "calco";
      }
    ];
  };

  age.secrets = {
    calcoEnv = {
      file = ../secrets/calco.env.age;
      mode = "0440";
      owner = "calco";
      group = "calco";
    };
    calcoOpencodeApiKey = {
      file = ../secrets/calco-opencode-api-key.age;
      mode = "0400";
      owner = "calco";
      group = "calco";
    };
    calcoTavilyApiKey = {
      file = ../secrets/calco-tavily-api-key.age;
      mode = "0400";
      owner = "calco";
      group = "calco";
    };
  };
  # CalCo rejects unlisted Host headers, and Caddy preserves the incoming one. Setting
  # this replaces the loopback default, so keep loopback for on-host debugging.
  systemd.services.calco-backend.environment.MCP_ALLOWED_HOSTS = lib.concatStringsSep "," [
    "${homelab.tailnetHost}:${toString config.homelab.services.calco.tailnet}"
    "localhost"
    "127.0.0.1"
    "[::1]"
  ];

  services.calco = {
    enable = true;
    port = config.homelab.services.calco.local;
    secretsFile = config.age.secrets.calcoEnv.path;
    assistant = {
      enable = true;
      endpoint = "https://opencode.ai/inference/go/openai/v1/chat/completions";
      model = "deepseek-v4.1-flash";
      supportsImages = true;
      authentication = {
        kind = "bearer";
        apiKeyFile = config.age.secrets.calcoOpencodeApiKey.path;
      };
      search.apiKeyFile = config.age.secrets.calcoTavilyApiKey.path;
    };
  };
}
