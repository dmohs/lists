podman build -t lists-service:$1 .
podman run --replace -d --name lists-service \
       --net lists-service-net \
       -v /mnt/data/lists:/data:Z \
       lists-service:$1
