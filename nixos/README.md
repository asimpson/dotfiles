# Nixos

To check what patch kernel version is present:

```nix
nix-instantiate --eval --strict -E '(import <nixpkgs> {}).linuxPackages_6_12.kernel.version'
```

# Fleet Operations (fin2)

Nix fetches the pinned `orbitSeed` in `fin2/configuration.nix` for first boot or
recovery. Fleet updates Orbit, osquery and Fleet Desktop under `/var/lib/orbit`.
Rebuilding NixOS leaves installed versions and enrollment state alone. Keep
`nix-ld` enabled for Fleet's osquery binary.

## Enrollment

The first switch from the Arch-based setup migrates the enrollment secret from
`/etc/default/orbit` to `/etc/nixos/fleet-enroll-secret` unless that file already
exists. Old system generations can still contain the previous secret.

For a fresh install, get the enrollment secret from IT. Before starting Orbit,
install the file containing only the secret as root, outside the Nix store:

```bash
sudo install -m 0600 -o root -g root /path/to/secret /etc/nixos/fleet-enroll-secret
sudo nixos-rebuild switch
```

Systemd loads the credential on service start. After rotating it, restart Orbit.

## Check the running agent

```bash
systemctl is-active orbit.service
/var/lib/orbit/bin/orbit/orbit --version
journalctl -u orbit.service -n 120 --no-pager
```

Look for the osquery and Fleet Desktop versions. If Orbit reports `end user
authentication required`, open the SSO URL from the journal or ask IT to check
your Okta assignment. Don't share device or SSO URLs from the log.
