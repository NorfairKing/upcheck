{ pkgs
, upcheck-nixos-module
}:
pkgs.testers.runNixOSTest (
  { lib, pkgs, ... }: {
    name = "upcheck-module-test";
    nodes.machine = {
      imports = [ upcheck-nixos-module ];
      # The test VM has no internet access, so upcheck needs a local web server to check against.
      services.nginx = {
        enable = true;
        virtualHosts.localhost.locations."/".return = "200 'upcheck test page'";
      };
      services.upcheck.enable = true;
      services.upcheck.config.checks = [
        {
          get = "http://localhost";
          status = 200;
        }
      ];
    };
    testScript = ''
      machine.start()
      machine.wait_for_unit("multi-user.target")
      machine.wait_for_unit("nginx.service")
      machine.wait_for_open_port(80)
      machine.succeed("systemctl start upcheck.service --wait")
      # The module writes the check report to the service user's home directory.
      report = machine.succeed("cat /root/.upcheck")
      assert "http://localhost" in report, report
    '';
  }
)
