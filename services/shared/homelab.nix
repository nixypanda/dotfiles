let
  hostName = "srt-n01-rivendell";
  lanAddress = "192.168.1.76";
  tailnetAddress = "100.111.225.48";
  tailnetHost = "${hostName}.tail7fbcc1.ts.net";
in
{
  inherit
    hostName
    lanAddress
    tailnetAddress
    tailnetHost
    ;

  tailnetUrl = port: "https://${tailnetHost}:${toString port}";
  localUrl = port: "http://127.0.0.1:${toString port}";

  firewall = {
    ssh = 22;
  };
}
