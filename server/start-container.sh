if [[ $(id -u) -ne 0 ]]; then
  echo "Must be run as root." >&2
  exit 1
fi

: "${1:?Must specify deploy tag.}"

podman run --replace -d --name lists-service \
       --net services-net \
       -v /mnt/data/lists:/data:Z \
       lists-service:$1
