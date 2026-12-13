FROM --platform=linux/amd64 opensuse/leap:15.6 AS opam-builder
RUN zypper refresh && zypper install -y gcc gcc-c++ make patch unzip bzip2 tar git curl sudo diffutils findutils libcap-devel gzip
RUN git clone --depth 1 --branch 2.4.1 https://github.com/ocaml/opam.git /tmp/opam
WORKDIR /tmp/opam
RUN make cold
RUN make install

FROM --platform=linux/amd64 opensuse/leap:15.6 AS day10-install-builder
RUN zypper refresh && zypper install -y gcc gcc-c++ make patch unzip bzip2 tar git curl diffutils findutils gzip
COPY --from=opam-builder [ "/usr/local/bin/opam", "/usr/local/bin/opam" ]
RUN opam init --disable-sandboxing -a --bare -y
ADD [ "https://api.github.com/repos/mtelvers/day10-install/git/refs/heads/master", "/tmp/day10-install.ref" ]
RUN git clone --depth 1 --branch master https://github.com/mtelvers/day10-install.git /tmp/day10-install
WORKDIR /tmp/day10-install
RUN opam switch create . 4.14.4 --deps-only -y
RUN opam exec -- dune build --release
RUN install -m 755 _build/default/bin/main.exe /usr/local/bin/day10-install

FROM --platform=linux/amd64 opensuse/leap:15.6
COPY [ "depexts", "/tmp/depexts" ]
ARG DAY10_BUILT
RUN zypper refresh && zypper update -y && zypper install -y gcc gcc-c++ make patch unzip bzip2 tar xz git curl openssl sudo rsync diffutils findutils m4 gawk which gzip && zypper -n mr -k --all && zypper -n ms -R --all && zypper -n mr -R --all && while read -r s; do [ -n "$s" ] || continue; zypper -n install --download-only $s || for p in $s; do zypper -n install --download-only $p || true; done; done < /tmp/depexts && rm -rf /tmp/depexts /tmp/prefetch
COPY --from=opam-builder [ "/usr/local/bin/opam", "/usr/local/bin/opam" ]
COPY --from=day10-install-builder [ "/usr/local/bin/day10-install", "/usr/local/bin/day10-install" ]
RUN if getent passwd 1000; then userdel -r $(id -nu 1000); fi
RUN groupadd --gid 1000 opam
RUN useradd --uid 1000 --gid 1000 --home-dir /home/opam --create-home --shell /bin/bash opam
RUN chown -R 1000:1000 /home/opam
RUN echo 'opam ALL=(ALL:ALL) NOPASSWD:ALL' > /etc/sudoers.d/opam
RUN chmod 440 /etc/sudoers.d/opam
RUN chown root:root /etc/sudoers.d/opam
COPY --chown=1000:1000 [ "opam-repository", "/home/opam/opam-repository" ]
USER 1000:1000
WORKDIR /home/opam
RUN opam init -k local -a /home/opam/opam-repository --bare --disable-sandboxing -y
RUN echo 'archive-mirrors: "https://opam.ocaml.org/cache"' >> /home/opam/.opam/config
RUN opam switch create default --empty
