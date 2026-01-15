podman build -t lists-service:$1 -f Containerfile .. \
  && ./start-container.sh $1
