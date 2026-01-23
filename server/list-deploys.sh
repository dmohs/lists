if [[ $(id -u) -ne 0 ]]; then
  echo "Must be run as root." >&2
  exit 1
fi

podman images lists-service
