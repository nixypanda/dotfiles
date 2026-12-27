# Lets the `ax53` CLI (modules/home/ax53.nix) log in to the router.
_: {
  age.secrets.ax53Password = {
    file = ../secrets/ax53-password.age;
    owner = "nixypanda";
    mode = "0400";
  };
}
