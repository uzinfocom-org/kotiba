flake:
{
  config,
  lib,
  pkgs,
  ...
}:
let
  inherit (lib)
    mkEnableOption
    mkOption
    mkIf
    mkMerge
    types
    ;

  package = flake.packages.${pkgs.stdenv.hostPlatform.system}.default;
  packageName = package.pname;
  cfg = config.services.${packageName};

  caddy = lib.mkIf (cfg.enable && cfg.proxy.enable && cfg.proxy.proxy == "caddy") {
    services.caddy.virtualHosts =
      lib.debug.traceIf (isNull cfg.proxy.domain)
        "proxy.domain can't be null, please specify it properly!"
        {
          "${cfg.proxy.domain}" = {
            serverAliases = cfg.proxy.aliases;
            extraConfig = ''
              reverse_proxy 127.0.0.1:${toString cfg.port}
            '';
          };
        };
  };

  nginx = lib.mkIf (cfg.enable && cfg.proxy.enable && cfg.proxy.proxy == "nginx") {
    services.nginx = {
      virtualHosts =
        lib.debug.traceIf (isNull cfg.proxy.domain)
          "proxy.domain can't be null, please specify it properly!"
          {
            "${cfg.proxy.domain}" = {
              addSSL = true;
              enableACME = true;
              serverAliases = cfg.proxy.aliases;
              locations."/" = {
                proxyPass = "http://127.0.0.1:${toString cfg.port}";
                proxyWebsockets = true;
              };
            };
          };
    };
  };

  postgres = lib.mkIf (cfg.enable && cfg.createDatabaseLocally) {
    services.postgresql = {
      enable = true;
      ensureDatabases = [ cfg.databaseName ];
      ensureUsers = [
        {
          name = cfg.user;
          ensureDBOwnership = true;
        }
      ];
    };
  };

  service = mkIf cfg.enable {
    users.users.${cfg.user} = {
      description = "${packageName} service user";
      isSystemUser = true;
      group = cfg.group;
      home = cfg.dataDir;
      useDefaultShell = true;
    };

    users.groups.${cfg.group} = { };

    systemd.tmpfiles.rules = [
      "d ${cfg.dataDir}         0770 ${cfg.user} ${cfg.group} -"
      "f /var/log/${packageName}/info.log  0640 ${cfg.user} ${cfg.group} -"
      "f /var/log/${packageName}/error.log 0640 ${cfg.user} ${cfg.group} -"
    ];

    systemd.targets.${packageName} = { };

    systemd.services."${packageName}-config" = {
      wantedBy = [ "multi-user.target" ];
      after = [ "systemd-tmpfiles-setup.service" ];
      requires = [ "systemd-tmpfiles-setup.service" ];

      serviceConfig = {
        Type = "oneshot";
        User = cfg.user;
        Group = cfg.group;
        Restart = "on-failure";
        RestartSec = "2s";
        RemainAfterExit = true;

        ReadWritePaths = [ cfg.dataDir ];

        ExecStartPre =
          let
            preStartFullPrivileges = ''
              set -o errexit -o pipefail -o nounset
              ${pkgs.coreutils}/bin/install -d -m 0770 -o ${cfg.user} -g ${cfg.group} ${cfg.dataDir}

            '';
          in
          "+${pkgs.writeShellScript "${packageName}-pre-start-full-privileges" preStartFullPrivileges}";

        ExecStart = pkgs.writeShellScript "${packageName}-config" ''
          set -o errexit -o pipefail -o nounset
          shopt -s inherit_errexit
          umask u=rwx,g=rx,o=
          ${pkgs.coreutils}/bin/install -m 0640 -o ${cfg.user} -g ${cfg.group} \
            ${toml-config} ${cfg.dataDir}/config.toml
          ${pkgs.coreutils}/bin/install -m 0640 -o ${cfg.user} -g ${cfg.group} \
            ${cfg.seedFile} ${cfg.dataDir}/seed.json
        '';
      };
    };

    systemd.services.${packageName} = {
      description = "${packageName} — Forgejo webhook bot";

      environment = {
        HOME = cfg.dataDir;
      };

      after = [
        "postgresql.service"
        "network.target"
        "${packageName}-config.service"
      ];
      requires = [ "postgresql.service" ];
      wants = [ "network-online.target" ];
      wantedBy = [ "multi-user.target" ];
      restartTriggers = [
        cfg.package
        toml-config
      ];
      path = [
        cfg.package
        pkgs.git
        pkgs.openssh
      ];

      serviceConfig = {
        User = cfg.user;
        Group = cfg.group;
        Restart = "always";
        RestartSec = "5s";
        RestartSteps = 5;
        RestartMaxDelaySec = "5min";
        RestartPreventExitStatus = "78";
        SyslogLevel = "debug";
        # StandardOutput = "append:/var/log/${packageName}/info.log";
        # StandardError = "append:/var/log/${packageName}/error.log";
        ExecStart = "${lib.getBin package}/bin/${cfg.executableName} -c ${toml-config}";
        ExecReload = "${pkgs.coreutils}/bin/kill -s HUP $MAINPID";

        StateDirectory = cfg.user;
        StateDirectoryMode = "0770";
        LogsDirectory = packageName;
        LogsDirectoryMode = "0750";

        ReadWritePaths = [
          cfg.dataDir
          "/var/log/${packageName}"
        ];

        CapabilityBoundingSet = [
          "AF_NETLINK"
          "AF_INET"
          "AF_INET6"
        ];
        LockPersonality = true;
        PrivateDevices = true;
        PrivateTmp = true;
        PrivateUsers = false;
        ProtectClock = true;
        ProtectControlGroups = true;
        ProtectHostname = true;
        ProtectKernelLogs = true;
        ProtectKernelTunables = true;
        ProtectSystem = "strict";
        ReadOnlyPaths = [ "/" ];
        RemoveIPC = true;
        RestrictAddressFamilies = [
          "AF_NETLINK"
          "AF_INET"
          "AF_INET6"
          "AF_UNIX"
        ];
        RestrictRealtime = true;
        RestrictSUIDSGID = true;
        SystemCallArchitectures = "native";
        UMask = "0027";
      };

      unitConfig = {
        StartLimitIntervalSec = 0;
      };
    };
  };

  toml = pkgs.formats.toml { };

  toml-config = toml.generate "config.toml" {
    dataDir = cfg.dataDir;
    port = cfg.port;
    database = cfg.database;
    databasePoolSize = cfg.databasePoolSize;
    forgejoUrl = cfg.forgejoUrl;
    orgs = lib.mapAttrs (_: o: {
      webhookSecret = o.webhookSecretFile;
      bot = {
        inherit (o.bot)
          login
          frId
          name
          email
          ;
        token = o.bot.tokenFile;
      };
    }) cfg.orgs;
    seedFile = "${cfg.dataDir}/seed.json";
  };

  asserts = lib.mkIf cfg.enable {
    assertions = [
      {
        assertion = cfg.orgs != { };
        message = "services.${packageName}.orgs must define at least one organization.";
      }
      {
        assertion =
          let
            names = map lib.toLower (lib.attrNames cfg.orgs);
          in
          lib.length names == lib.length (lib.unique names);
        message = "services.${packageName}.orgs has names which differ only in case.";
      }
    ];
    warnings = [
      (lib.mkIf (
        cfg.proxy.enable && cfg.proxy.domain == null
      ) "services.${packageName}.proxy.domain must be set in order to properly generate certificate!")
    ];
  };
in
{
  options = with lib; {
    services.${packageName} = {
      enable = mkEnableOption ''
        ${packageName} running.
      '';

      proxy = {
        enable = mkEnableOption ''
          Proxy reversed method of deployment
        '';

        domain = mkOption {
          type = with types; nullOr str;
          default = null;
          example = "kotiba.uz";
          description = "Domain to use while adding configurations to web proxy server";
        };

        aliases = mkOption {
          type = with types; listOf str;
          default = [ ];
          example = [ "www.kotiba.uz" ];
          description = "List of domain aliases to add to domain";
        };

        proxy = mkOption {
          type =
            with types;
            nullOr (enum [
              "nginx"
              "caddy"
            ]);
          default = "caddy";
          description = "Proxy reverse software for hosting website";
        };
      };

      host = mkOption {
        type = types.str;
        default = "127.0.0.1";
        description = "Hostname for kotiba to bind";
      };

      port = mkOption {
        type = types.int;
        default = 4343;
        description = "Port for kotiba's webhook HTTP server";
      };

      user = mkOption {
        type = types.str;
        default = "kotiba";
        description = "User for running the service";
      };

      group = mkOption {
        type = types.str;
        default = "kotiba";
        description = "Group for running the service";
      };

      dataDir = mkOption {
        type = types.str;
        default = "/var/lib/kotiba";
        description = ''
          The path where kotiba keeps its config and data.
        '';
      };

      createDatabaseLocally = mkOption {
        type = types.bool;
        default = false;
        example = true;
        description = ''
          Whether to automatically create the PostgreSQL database and role
          locally via NixOS' `services.postgresql` module (ensureDatabases /
          ensureUsers with `ensureDBOwnership`).

          When enabled, the systemd service and its config generation unit
          are ordered after `postgresql.service`, and the `database` option
          defaults to connecting over the local UNIX socket as
          `${cfg.user}` using peer authentication.

          If you use an external/remote PostgreSQL instance, leave this
          disabled and set `database` (and `databaseName` if relevant)
          yourself.
        '';
      };

      databaseName = mkOption {
        type = types.str;
        default = packageName;
        description = ''
          Name of the database to create when `createDatabaseLocally` is
          enabled.
        '';
      };

      database = mkOption {
        type = types.str;
        default =
          if cfg.createDatabaseLocally then
            "postgresql:///${cfg.databaseName}?host=/run/postgresql&user=${cfg.user}"
          else
            "postgresql://postgres:postgres@localhost:5432/kotiba";
        example = "postgresql://postgres:postgres@localhost:5432/kotiba";
        description = ''
          Database connection URI, used to store BackportRecord and other state.
        '';
      };

      databasePoolSize = mkOption {
        type = types.int;
        default = 10;
        example = 10;
        description = ''
          Database connection pool size.
        '';
      };

      forgejoUrl = mkOption {
        type = types.str;
        example = "https://forgejo.uzinfocom.uz";
        description = ''
          Base URL of the Forgejo instance kotiba talks to.
        '';
      };

      orgs = mkOption {
        default = { };
        example = {
          mikki-org = {
            webhookSecretFile = "/run/secrets/kotiba-mikki-org-webhook";
            bot = {
              login = "kotiba";
              frId = 8;
              tokenFile = "/run/secrets/kotiba-mikki-org-token";
              name = "Kotiba";
              email = "kotiba@something.com";
            };
          };
        };
        description = ''
          Organizations kotiba serves. The attribute name must match the owner
          (organization) login in webhook payloads, compared case-insensitively.
          Each org has its own webhook secret and its own bot account. All files
          are read at startup, so they never enter the Nix store.
        '';
        type = types.attrsOf (
          types.submodule {
            options = {
              webhookSecretFile = mkOption {
                type = types.str;
                description = "Path to a file with the HMAC secret of this org's webhook. Must not be empty.";
              };
              bot = {
                login = mkOption {
                  type = types.str;
                  description = "Forgejo login of the bot.";
                };
                frId = mkOption {
                  type = types.int;
                  description = "Forgejo user id of the bot.";
                };
                tokenFile = mkOption {
                  type = types.str;
                  description = "Path to a file with the bot's API token.";
                };
                name = mkOption {
                  type = types.str;
                  description = "Git author name of the bot.";
                };
                email = mkOption {
                  type = types.str;
                  description = "Git author email of the bot.";
                };
              };
            };
          }
        );
      };

      seedFile = mkOption {
        type = types.str;
        default = "${package}/share/kotiba/seed.json";
        description = ''
          Path to the seed JSON file. Defaults to the one bundled with the package.
        '';
      };

      executableName = mkOption {
        type = types.str;
        default = packageName;
        description = ''
          Name of the executable inside the package's bin/ output, in case
          it differs from the derivation name.
        '';
      };

      package = mkOption {
        type = types.package;
        default = package;
        description = ''
          Compiled kotiba package to use with the service.
        '';
      };

      bots = mkOption {
        type =
          with types;
          listOf (submodule {
            options = {
              login = mkOption {
                type = types.str;
                example = "support";
                description = "Login name for the bot.";
              };
              frId = mkOption {
                type = types.int;
                example = 8;
                description = "Forgejo ID associated with the bot.";
              };
            };
          });
        default = [ ];
        example = [
          {
            login = "support";
            frId = 8;
          }
        ];
        description = ''
          List of bot configurations to generate [[bots]] arrays in TOML.
        '';
      };
    };
  };
  config = mkMerge [
    asserts
    service
    caddy
    nginx
    postgres
  ];
}
