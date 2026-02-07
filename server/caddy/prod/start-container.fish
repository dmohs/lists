#!/usr/bin/env fish

if test (id -u) -ne 0
  echo 'Must be run as root.' >&2
  exit 1
end

set publicip (string match -r 'src (\d+\.\d+\.\d+\.\d+)' (ip route get 1.1.1.1))[2]
echo "Public IP: $publicip" >&2

podman build -t caddy -f ../Containerfile . \
    && podman run -d --replace --name caddy \
              -p $publicip:80:80 -p $publicip:443:443 --network services-net \
              -v caddy-data:/data \
              caddy
