podman run -d --replace --name caddy \
       -p 80:80 -p 443:443 --network lists-service-net \
       -v caddy-data:/data \
       caddy
