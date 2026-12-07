{ config, pkgs, ... }:

{
  services.vikunja = {
    enable = true;
    frontendScheme = "http";
    frontendHostname = "localhost";
    port = 3456;
    database = {
      type = "postgres";
      host = "/run/postgresql";
      user = "vikunja";
      database = "vikunja";
    };
    # JWT secret kept out of the repo: the file must contain
    # VIKUNJA_SERVICE_JWTSECRET=<random hex> and be root-readable only.
    environmentFiles = [ "/var/lib/secrets/vikunja.env" ];
  };

  # Vikunja connects over the local socket using peer authentication
  services.postgresql = {
    enable = true;
    ensureDatabases = [ "vikunja" ];
    ensureUsers = [{
      name = "vikunja";
      ensureDBOwnership = true;
    }];
  };
}
