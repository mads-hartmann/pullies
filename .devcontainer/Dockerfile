FROM mcr.microsoft.com/devcontainers/base:2.0.4-noble

# Install opam and the system libraries required to build the OCaml/Reason
# dependencies declared in pullies.opam (ssl, tls, cohttp, async, lwt, ...).
RUN apt-get update && export DEBIAN_FRONTEND=noninteractive \
    && apt-get -y install --no-install-recommends \
        opam \
        m4 \
        pkg-config \
        build-essential \
        libssl-dev \
        libgmp-dev \
        zlib1g-dev \
    && apt-get clean -y \
    && rm -rf /var/lib/apt/lists/*
