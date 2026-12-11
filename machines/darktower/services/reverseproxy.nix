{ config, robotdisco-secrets, ... }:

{
  age.secrets.acme.file = "${robotdisco-secrets}/acme.age";

  containers = {
    reverseproxy = {
      autoStart = true;
      privateNetwork = true;
      hostBridge = "br50";
      localAddress = "192.168.50.99/24";
      # agenix decrypts on the host; expose the secret inside the container.
      bindMounts.${config.age.secrets.acme.path} = {
        hostPath = config.age.secrets.acme.path;
        isReadOnly = true;
      };
      config = {
        system.stateVersion = "21.05";

        networking = {
          defaultGateway = "192.168.50.1";
          firewall = {
            allowedTCPPorts = [
              80
              443
            ];
          };
          nameservers = [ "192.168.50.1" ];
        };

        security.acme = {
          acceptTerms = true;
          defaults = {
            environmentFile = config.age.secrets.acme.path;
            dnsProvider = "easydns";
            email = "gdcosta+letsencrypt@gmail.com";
          };
          # One wildcard cert shared by every vhost (via useACMEHost),
          # instead of a cert per subdomain.
          certs."robot-disco.net" = {
            domain = "*.robot-disco.net";
            group = "nginx";
          };
        };

        services.nginx = {
          enable = true;
          defaultListenAddresses = [ "192.168.50.99" ];
          recommendedBrotliSettings = true;
          recommendedOptimisation = true;
          recommendedTlsSettings = true;
          recommendedGzipSettings = true;
          recommendedProxySettings = true;
        };
      };
    };
  };

  networking.firewall = {
    interfaces.br50.allowedTCPPorts = [
      80
      443
    ];
  };
}
