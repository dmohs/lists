podman run --replace -d --name lists-service \
       --net lists-service-net \
       -v /mnt/data:/data \
       lists-service
