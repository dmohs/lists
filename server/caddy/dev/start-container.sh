podman build -t caddy -f ../Containerfile .
podman run -d --replace --name caddy \
       --network host \
       -v caddy-data:/data \
       caddy
