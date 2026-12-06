# One image runs everything: the Lean toolchain builds the site and the runtime,
# `qmbot` serves the site + API and runs the Telegram bot.
FROM ubuntu:24.04

RUN apt-get update \
 && apt-get install -y --no-install-recommends curl ca-certificates git socat xz-utils \
 && rm -rf /var/lib/apt/lists/*

ENV ELAN_HOME=/opt/elan
ENV PATH=/opt/elan/bin:$PATH
RUN curl -sSf https://raw.githubusercontent.com/leanprover/elan/master/elan-init.sh \
    | sh -s -- -y --default-toolchain none

WORKDIR /app
COPY lean-toolchain lakefile.toml ./
RUN elan toolchain install "$(cat lean-toolchain)"

COPY . .
RUN lake build qmantis site qmbot \
 && lake exe site

ENV PORT=10000
EXPOSE 10000
CMD ["/app/.lake/build/bin/qmbot"]
