if [[ $(id -u) -ne 0 ]]; then
  echo "Must be run as root." >&2
  exit 1
fi

podman build -t caddy -f ../Containerfile . \
    && podman run -d --replace --name caddy \
              -p 80:80 -p 443:443 --network services-net \
              -v caddy-data:/data \
              caddy
