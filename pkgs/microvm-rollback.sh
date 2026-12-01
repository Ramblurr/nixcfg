# Runs as root on the VM host: microvm-rollback.sh <guest state dir> <guest>
set -euo pipefail
cd "$1"
[[ -e old ]] || { echo "$2 has no old runner to roll back to" >&2; exit 1; }
current=$(readlink current)
previous=$(readlink old)
ln -sfnT "$previous" current.rollback
mv -Tf current.rollback current
ln -sfnT "$current" old.rollback
mv -Tf old.rollback old
system=$(grep -o -m1 "init=/nix/store/[^ ]*/init" current/bin/microvm-run || true)
if [[ -n $system ]]; then
  system=${system#init=}
  ln -sfnT "${system%/init}" toplevel
fi
echo "Restarting $2 onto $previous"
systemctl restart "microvm@$2.service"
