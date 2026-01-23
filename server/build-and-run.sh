if [[ $(id -u) -ne 0 ]]; then
  echo "Must be run as root." >&2
  exit 1
fi

: "${1:?Must specify deploy tag.}"

podman build -t lists-service:$1 -f Containerfile .. \
  && ./start-container.sh $1
