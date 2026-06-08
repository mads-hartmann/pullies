FROM mcr.microsoft.com/devcontainers/base:ubuntu-24.04

# System packages required to build OCaml/opam switches and the project's native
# dependencies (ssl/tls -> libssl, core/zarith -> libgmp, opam sandbox -> bubblewrap).
RUN apt-get update && export DEBIAN_FRONTEND=noninteractive \
    && apt-get -y install --no-install-recommends \
        opam \
        build-essential \
        m4 \
        pkg-config \
        bubblewrap \
        unzip \
        libgmp-dev \
        libssl-dev \
        libffi-dev \
        zlib1g-dev \
    && apt-get clean -y \
    && rm -rf /var/lib/apt/lists/*
