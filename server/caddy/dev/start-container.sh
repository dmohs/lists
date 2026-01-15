podman build -t caddy -f ../Containerfile .
podman run --rm --replace --name caddy \
       --network host \
       -v caddy-data:/data \
       caddy
