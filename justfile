# Useful commands for building and deploying the nix-configs

# List all available commands
default:
    @just --list

build IMG:
	nix build .#images.{{IMG}}

flash DEVICE IMG=shell('ls ./result/iso/nixos-*.iso'):
	sudo dd if={{IMG}} of={{DEVICE}} status=progress bs=4M conv=fsync

flash-sd DEVICE IMG=shell('ls ./result/sd-image/nixos-image-sd-card-*.img'):
	sudo dd if={{IMG}} of={{DEVICE}} status=progress bs=4M conv=fsync

# Show install commands
help-install MACHINE:
    @echo "just disko {{MACHINE}}"
    @echo "just install {{MACHINE}}"

# Dry-run the disko configuration (formatting and mounting) for specified machine.
test-disko MACHINE:
    sudo nix --experimental-features "nix-command flakes" run github:nix-community/disko -- --mode destroy,format,mount --dry-run ./hosts/{{MACHINE}}/disk-config.nix

# Step 1 for fresh install:
# Run the disko configuration (formatting and mounting) for specified machine.
disko MACHINE:
    [ -f /tmp/initrd.key ] || (umask 077 && head -c 512 /dev/random > /tmp/initrd.key)
    sudo nix --experimental-features "nix-command flakes" run github:nix-community/disko -- --mode destroy,format,mount --yes-wipe-all-disks ./hosts/{{MACHINE}}/disk-config.nix

# Print a new hardware-configuration.nix file
show-hardware-config:
    [ -d "/iso" ] && sudo nixos-generate-config --root /mnt --show-hardware-config || sudo nixos-generate-config --show-hardware-config

# Copy AGE keys to a booted ISO session
send-age-keys TARGET_HOST:
	rsync -ahv --mkpath ~/.config/sops/age root@{{TARGET_HOST}}:/root/.config/sops/
	ssh root@{{TARGET_HOST}} "chmod 700 /root/.config/sops/age && chmod 600 /root/.config/sops/age/keys.txt"

# Copy GitHub-registered SSH keys to a booted ISO session
send-ssh-keys TARGET_HOST KEYFILE="iso_id_ed25519":
	rsync -ahvL --mkpath ~/.ssh/{{KEYFILE}} ~/.ssh/{{KEYFILE}}.pub root@{{TARGET_HOST}}:/root/.ssh/
	ssh root@{{TARGET_HOST}} "chmod 700 /root/.ssh && chmod 600 /root/.ssh/{{KEYFILE}} && chmod 644 /root/.ssh/{{KEYFILE}}.pub && ssh-keyscan github.com >> /root/.ssh/known_hosts && printf 'Host github.com\n  IdentityFile /root/.ssh/{{KEYFILE}}\n  IdentitiesOnly yes\n' > /root/.ssh/config && chmod 600 /root/.ssh/config"

# Copy a pre-generated SSH host key to a booted ISO session
send-host-key TARGET_HOST KEYFILE:
	scp {{KEYFILE}} {{KEYFILE}}.pub root@{{TARGET_HOST}}:/root/

# Step 2 for fresh install:
# Generate hardware configuration, optionally install flake dependecies, and install NixOS
install MACHINE:
	#!/usr/bin/env sh
	[ -d "/mnt/boot" ] || just disko {{MACHINE}}
	sudo nixos-generate-config --kernel latest --no-filesystems --root /mnt
	if [ -d "/home/nixos/nix-config" ]; then
	    sudo mkdir -p /mnt/root
		sudo cp -r /home/nixos/nix-config /mnt/root/nix-config
		sudo install -o root -g root -m 644 /mnt/etc/nixos/hardware-configuration.nix /mnt/root/nix-config/hosts/{{MACHINE}}/
	fi
	if [ -d "/root/.config/sops" ]; then
	    sudo mkdir -p /mnt/root/.config/sops/age
		sudo cp -r /root/.config/sops/. /mnt/root/.config/sops/
		sudo chmod 700 /mnt/root/.config/sops
		sudo chmod 600 /mnt/root/.config/sops/age/keys.txt
	fi
	if sudo test -f /root/ssh_host_ed25519_key; then
	    sudo install -d -m 755 /mnt/etc/ssh
	    sudo install -m 600 /root/ssh_host_ed25519_key /mnt/etc/ssh/
	    sudo install -m 644 /root/ssh_host_ed25519_key.pub /mnt/etc/ssh/
	fi
	if sudo test -f /tmp/initrd.key; then
	    sudo install -d -m 700 /mnt/etc/secrets
	    sudo install -m 600 /tmp/initrd.key /mnt/etc/secrets/initrd.key
	fi
	if [ -d "/home/nixos/nix-config" ]; then
	    sudo nixos-install --flake /mnt/root/nix-config#{{MACHINE}} || exit 1
	else
	    if [ -f "/iso/local/etc/nixos/configuration.nix" ]; then
		    sudo mkdir -p /mnt/etc/nixos
			sudo cp /iso/local/etc/nixos/configuration.nix /mnt/etc/nixos/configuration.nix
		fi
		sudo nixos-install || exit 1
	fi
	if sudo test -f /root/.config/sops/age/keys.txt && [ -d "/mnt/home/phdenzel" ]; then
	    OWNER=$(stat -c %u /mnt/home/phdenzel)
	    GROUP=$(stat -c %g /mnt/home/phdenzel)
	    sudo install -d -o "$OWNER" -g "$GROUP" -m 755 /mnt/home/phdenzel/.config
	    sudo install -d -o "$OWNER" -g "$GROUP" -m 700 /mnt/home/phdenzel/.config/sops /mnt/home/phdenzel/.config/sops/age
	    sudo install -o "$OWNER" -g "$GROUP" -m 600 /root/.config/sops/age/keys.txt /mnt/home/phdenzel/.config/sops/age/
	fi

# Append a host age key to the .sops.yaml file
host-age-key HOST KEYFILE="/etc/ssh/ssh_host_ed25519_key.pub":
    AGE_KEY="$(cat {{KEYFILE}} | ssh-to-age)" && yq -i ".keys[1][]+=[\"$AGE_KEY\"] | .keys[1][][-1] anchor = \"{{HOST}}\"" .sops.yaml
    @just update-secrets

# Update secrets.yaml files with new authorized keys
update-secrets:
    [ -f "${HOME}/.config/sops/age/keys.txt" ] && sops updatekeys hosts/secrets.yaml && sops updatekeys home/phdenzel/secrets.yaml  || echo "Install authorized AGE keys and run `just update-secrets` again."

# Pin another NV-Kernels tag for the GB10 and regenerate its kernel config
update-gb10-kernel TAG:
	#!/usr/bin/env bash
	set -euo pipefail
	dir=pkgs/linux-nvidia-gb10
	prefetched=$(nix flake prefetch --json "github:NVIDIA/NV-Kernels/{{TAG}}")
	src=$(jq -r .storePath <<<"$prefetched")
	version=$(awk -F' = ' '/^VERSION/{v=$2} /^PATCHLEVEL/{p=$2} /^SUBLEVEL/{s=$2} END{print v"."p"."s}' "$src/Makefile")
	jq -n --arg tag "{{TAG}}" --arg version "$version" --arg hash "$(jq -r .hash <<<"$prefetched")" \
		'{tag: $tag, version: $version, hash: $hash}' > "$dir/source.json"
	config=$(nix build --no-link --print-out-paths .#packages.aarch64-linux.linux-nvidia-gb10.generatedConfig)
	install -m 644 "$config" "$dir/config"
	git diff --stat -- "$dir"

# Dump pizauth
spiz:
	pizauth dump | age --encrypt --output pizauth.age -r age10eyh3zd3kusensxuy6j0g82x3qdjguju9r7ryk35zyl67j8w9gxqgx0aqp
	mv pizauth.age ~/.config/

# Restore pizauth
repiz:
	age --decrypt -i ~/.config/sops/age/keys.txt -o - ~/.config/pizauth.age | pizauth restore

# Show what a rebuild would build locally / fetch, without building anything
rbd MACHINE:
    nixos-rebuild dry-build --flake .#{{MACHINE}}

# Build the system closure without activating it (safe to interrupt/retry)
rbb MACHINE:
    nixos-rebuild build --flake .#{{MACHINE}}

# Rebuild switch shorthand; with TARGET, build locally and deploy to root@TARGET over SSH
rbs MACHINE TARGET="":
    {{ if TARGET == "" { "sudo nixos-rebuild switch --show-trace --flake .#" + MACHINE } else { "nixos-rebuild switch --show-trace --flake .#" + MACHINE + " --target-host root@" + TARGET } }}
# Upload the parts of MACHINE's system that cache.nixos.org lacks to the harmonia cache
cache-push MACHINE:
	#!/usr/bin/env bash
	set -euo pipefail
	out=$(nix build --no-link --print-out-paths ".#nixosConfigurations.{{MACHINE}}.config.system.build.toplevel")
	missing=$(mktemp)
	trap 'rm -f "$missing"' EXIT
	nix path-info -r "$out" | xargs -P 32 -I{} sh -c \
		'h=$(basename {} | cut -c1-32); curl -sfI -o /dev/null "https://cache.nixos.org/$h.narinfo" || echo {}' > "$missing"
	echo "Uploading $(wc -l < "$missing") paths to ygdrasil"
	xargs -a "$missing" nix copy --no-check-sigs --substitute-on-destination --to ssh-ng://ygdrasil.home

# Rebuild switch shorthand for darwin
dbs MACHINE:
	sudo darwin-rebuild switch --flake .#{{MACHINE}}

rep:
	sudo nix-store --repair --verify --check-contents

gc:
	sudo nix-collect-garbage -d

gcn DAYS:
	sudo nix-collect-garbage --delete-older-than {{DAYS}}d

# Erase the USB stick labelled LABEL (FilesBkp|MusicBkp|PicturesBkp), reformat it as ext4 and create an empty, unencrypted borg repository
usb-init LABEL:
	#!/usr/bin/env bash
	set -euo pipefail
	case "{{LABEL}}" in FilesBkp|MusicBkp|PicturesBkp) ;; *) echo "unknown stick: {{LABEL}}" >&2; exit 1 ;; esac
	dev=$(readlink -e "/dev/disk/by-label/{{LABEL}}")
	disk=$(lsblk -dno PKNAME "$dev")
	[ "$(lsblk -dno TRAN "/dev/$disk")" = usb ] || { echo "$dev is not on a USB device" >&2; exit 1; }
	lsblk -o NAME,SIZE,FSTYPE,LABEL,MODEL,FSUSED,MOUNTPOINT "/dev/$disk"
	read -rp "Everything on $dev will be erased. Type {{LABEL}} to continue: " answer
	[ "$answer" = "{{LABEL}}" ] || { echo "aborted"; exit 1; }
	mkfs=$(nix shell --inputs-from . nixpkgs#e2fsprogs -c which mkfs.ext4)
	if findmnt "$dev" >/dev/null; then udisksctl unmount -b "$dev"; fi
	sudo "$mkfs" -F -m 0 -T largefile -L "{{LABEL}}" -E "root_owner=$(id -u):$(id -g)" "$dev"
	sudo udevadm settle
	findmnt "$dev" >/dev/null || udisksctl mount -b "$dev"
	repo="$(findmnt -nro TARGET "$dev")/borg"
	nix shell --inputs-from . nixpkgs#borgbackup -c borg init --encryption none "$repo"
	nix shell --inputs-from . nixpkgs#borgbackup -c borg config "$repo" additional_free_space 1G

# Back up to the USB stick labelled LABEL: FilesBkp (home without media), MusicBkp (~/Music/Library) or PicturesBkp (~/Pictures)
usb-backup LABEL:
	#!/usr/bin/env bash
	set -euo pipefail
	exclude=()
	case "{{LABEL}}" in
		FilesBkp)
			src="$HOME"
			for path in \
				Music Pictures Videos \
				.cache .venvs .gvfs .npm .rustup .cargo/registry \
				.local/share/Steam .local/share/Trash .local/share/baloo .local/share/containers
			do
				exclude+=(--exclude "pp:$HOME/$path")
			done
			exclude+=(--exclude-if-present pyvenv.cfg --exclude "*/node_modules" --exclude "*/__pycache__" --exclude "*/.Trash-*") ;;
		MusicBkp) src="$HOME/Music/Library" ;;
		PicturesBkp) src="$HOME/Pictures" ;;
		*) echo "unknown stick: {{LABEL}}" >&2; exit 1 ;;
	esac
	dev=$(readlink -e "/dev/disk/by-label/{{LABEL}}")
	findmnt "$dev" >/dev/null || udisksctl mount -b "$dev"
	export BORG_REPO="$(findmnt -nro TARGET "$dev")/borg"
	export BORG_UNKNOWN_UNENCRYPTED_REPO_ACCESS_IS_OK=yes
	borg() { nix shell --inputs-from . nixpkgs#borgbackup -c borg "$@"; }
	borg create --stats --progress --one-file-system --exclude-caches --compression auto,zstd \
		"${exclude[@]}" "::{hostname}-{now:%Y-%m-%dT%H:%M:%S}" "$src" || [ $? -eq 1 ]
	borg prune --list --keep-monthly 12
	borg compact

# Verify all data in the borg repository on the USB stick labelled LABEL
usb-check LABEL:
	#!/usr/bin/env bash
	set -euo pipefail
	dev=$(readlink -e "/dev/disk/by-label/{{LABEL}}")
	findmnt "$dev" >/dev/null || udisksctl mount -b "$dev"
	export BORG_UNKNOWN_UNENCRYPTED_REPO_ACCESS_IS_OK=yes
	nix shell --inputs-from . nixpkgs#borgbackup -c borg check --verify-data --progress "$(findmnt -nro TARGET "$dev")/borg"
