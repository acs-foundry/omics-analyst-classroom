#!/usr/bin/env bash
# Deploy Omics Atelier Classroom image over SSH (D5 = option c: docker save | ssh docker load).
# Usage: ./scripts/desplegar.sh <image.tar|image:tag> <user@host> <remote_dir>
set -euo pipefail

if [ "$#" -ne 3 ]; then
    echo "Usage: $0 <image.tar|image:tag> <user@host> <remote_dir>" >&2
    exit 2
fi

IMAGE_ARG="$1"
REMOTE="$2"
REMOTE_DIR="$3"

if [ -f "$IMAGE_ARG" ]; then
    echo "Loading image archive $IMAGE_ARG on $REMOTE..."
    ssh "$REMOTE" "docker load" < "$IMAGE_ARG"
else
    echo "Streaming local image $IMAGE_ARG to $REMOTE..."
    docker save "$IMAGE_ARG" | ssh "$REMOTE" "docker load"
fi

echo "Restarting compose stack on $REMOTE:$REMOTE_DIR..."
ssh "$REMOTE" "cd '$REMOTE_DIR' && docker compose -f compose.servidor.yml up -d"
echo "Done."
