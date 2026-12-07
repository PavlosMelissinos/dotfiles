#!/usr/bin/env bash

# NixOS Installation Script for VM Migration Testing
# This script automates the entire NixOS installation process that was
# previously done manually during VM testing.

set -euo pipefail

# Configuration variables
TARGET_DISK="/dev/sda"  # Adjust for your target disk (sda for VM, sda for physical)
EFI_SIZE="512M"
SWAP_SIZE="2G"
HOSTNAME="localhost-nixos"
USERNAME="pavlos"

# Colors for output
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
BLUE='\033[0;34m'
NC='\033[0m' # No Color

log() {
    echo -e "${BLUE}[INFO]${NC} $*"
}

warn() {
    echo -e "${YELLOW}[WARN]${NC} $*"
}

error() {
    echo -e "${RED}[ERROR]${NC} $*"
    exit 1
}

success() {
    echo -e "${GREEN}[SUCCESS]${NC} $*"
}

# Verify we're running as root
if [[ $EUID -ne 0 ]]; then
    error "This script must be run as root. Use: sudo $0"
fi

# Verify target disk exists
if [[ ! -b "$TARGET_DISK" ]]; then
    error "Target disk $TARGET_DISK does not exist!"
fi

# Warning about data destruction
warn "This will DESTROY ALL DATA on $TARGET_DISK!"
echo -n "Are you sure you want to continue? (type 'yes' to confirm): "
read -r confirmation
if [[ "$confirmation" != "yes" ]]; then
    error "Installation cancelled."
fi

log "Starting NixOS installation on $TARGET_DISK"

# Step 1: Partition the disk
log "Creating partitions on $TARGET_DISK"
parted -s "$TARGET_DISK" mklabel gpt
parted -s "$TARGET_DISK" mkpart ESP fat32 1MiB "$EFI_SIZE"
parted -s "$TARGET_DISK" mkpart swap linux-swap "$EFI_SIZE" "$(( ${EFI_SIZE%M} + ${SWAP_SIZE%G} * 1024 ))MiB"
parted -s "$TARGET_DISK" mkpart root ext4 "$(( ${EFI_SIZE%M} + ${SWAP_SIZE%G} * 1024 ))MiB" 100%
parted -s "$TARGET_DISK" set 1 esp on

# Wait for partition devices to be ready
sleep 2

# Determine partition devices
if [[ "$TARGET_DISK" == *"nvme"* ]]; then
    EFI_PART="${TARGET_DISK}p1"
    SWAP_PART="${TARGET_DISK}p2"
    ROOT_PART="${TARGET_DISK}p3"
else
    EFI_PART="${TARGET_DISK}1"
    SWAP_PART="${TARGET_DISK}2"
    ROOT_PART="${TARGET_DISK}3"
fi

log "Partition layout:"
log "  EFI:  $EFI_PART ($EFI_SIZE)"
log "  SWAP: $SWAP_PART ($SWAP_SIZE)"
log "  ROOT: $ROOT_PART (remaining space)"

# Step 2: Format partitions
log "Formatting partitions"
mkfs.fat -F 32 -n BOOT "$EFI_PART"
mkswap -L swap "$SWAP_PART"
mkfs.ext4 -L root "$ROOT_PART"

# Step 3: Mount filesystems
log "Mounting filesystems"
mount "$ROOT_PART" /mnt
mkdir -p /mnt/boot
mount "$EFI_PART" /mnt/boot
swapon "$SWAP_PART"

# Step 4: Generate hardware configuration
log "Generating hardware configuration"
nixos-generate-config --root /mnt

# Verify hardware-configuration.nix was created correctly
if [[ ! -f /mnt/etc/nixos/hardware-configuration.nix ]]; then
    error "Failed to generate hardware-configuration.nix"
fi

# Quick check that it has the correct filesystem types
if ! grep -q "ext4" /mnt/etc/nixos/hardware-configuration.nix; then
    warn "hardware-configuration.nix may not have detected ext4 filesystem correctly"
fi

log "Hardware configuration generated successfully"

# Step 5: Copy the dotfiles repo (flake root) into the target system
log "Copying dotfiles repository to /mnt/etc/nixos"

# The flake lives at the repo root (ADR-0020); home-manager modules and
# raw configs come along because they sit inside the same tree.
DOTFILES_DIR="${DOTFILES_DIR:-/home/pavlos/workspace/dotfiles}"
if [[ ! -f "$DOTFILES_DIR/flake.nix" ]]; then
    error "Dotfiles repository not found at $DOTFILES_DIR (set DOTFILES_DIR)"
fi

# Keep the generated hardware-configuration.nix from step 4
cp /mnt/etc/nixos/hardware-configuration.nix /tmp/hardware-configuration.nix
rm -rf /mnt/etc/nixos
mkdir -p /mnt/etc/nixos
(cd "$DOTFILES_DIR" && tar --exclude=.git -cf - .) | tar -xf - -C /mnt/etc/nixos
cp /tmp/hardware-configuration.nix /mnt/etc/nixos/nixos/hardware-configuration.nix

log "Configuration files copied successfully"

# Step 6: Run NixOS installation
# --impure: configuration.nix probes the filesystem for the gitignored,
# machine-specific hardware-configuration.nix.
log "Running NixOS installation (this may take several minutes)"
nixos-install --root /mnt --flake /mnt/etc/nixos#localhost-nixos --impure --no-root-passwd

success "NixOS installation completed successfully!"
log ""
log "Next steps:"
log "1. Reboot into your new NixOS system"
log "2. Login as user '$USERNAME' with password 'temppass123'"
log "3. Change your password: passwd"
log "4. Clone the dotfiles repo and apply it from there:"
log "   git clone <repo-url> ~/workspace/dotfiles"
log "   cd ~/workspace/dotfiles && nixos-switch"

warn "The system is ready for reboot. Run 'reboot' to start your new NixOS system."
