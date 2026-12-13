FROM --platform=linux/amd64 quay.io/centos/centos:stream9 AS opam-builder
RUN dnf config-manager --set-enabled crb && dnf install -y epel-release && yum makecache && yum install -y --allowerasing gcc gcc-c++ make patch unzip bzip2 tar git curl openssl sudo diffutils findutils libcap-devel
RUN git clone --depth 1 --branch 2.4.1 https://github.com/ocaml/opam.git /tmp/opam
WORKDIR /tmp/opam
RUN make cold
RUN make install

FROM --platform=linux/amd64 quay.io/centos/centos:stream9 AS day10-install-builder
RUN dnf config-manager --set-enabled crb && dnf install -y epel-release && yum makecache && yum install -y --allowerasing gcc gcc-c++ make patch unzip bzip2 tar git curl diffutils findutils bubblewrap
COPY --from=opam-builder [ "/usr/local/bin/opam", "/usr/local/bin/opam" ]
RUN opam init --disable-sandboxing -a --bare -y
ADD [ "https://api.github.com/repos/mtelvers/day10-install/git/refs/heads/master", "/tmp/day10-install.ref" ]
RUN git clone --depth 1 --branch master https://github.com/mtelvers/day10-install.git /tmp/day10-install
WORKDIR /tmp/day10-install
RUN opam switch create . 4.14.4 --deps-only -y
RUN opam exec -- dune build --release
RUN install -m 755 _build/default/bin/main.exe /usr/local/bin/day10-install

FROM --platform=linux/amd64 quay.io/centos/centos:stream9
COPY [ "depexts", "/tmp/depexts" ]
ARG DAY10_BUILT
RUN dnf config-manager --set-enabled crb && dnf install -y epel-release && yum makecache && yum update -y && yum install -y --allowerasing gcc gcc-c++ make patch unzip bzip2 tar xz git curl openssl sudo rsync diffutils findutils m4 gawk which bubblewrap && printf 'keepcache=True\nmetadata_expire=never\n' >> /etc/dnf/dnf.conf && for f in /etc/yum.repos.d/*.repo /usr/share/dnf5/repos.d/*.repo; do if [ -f "$f" ]; then sed -i 's/^metadata_expire=.*/metadata_expire=never/' "$f"; fi; done && while read -r s; do [ -n "$s" ] || continue; yum install -y --downloadonly $s || for p in $s; do yum install -y --downloadonly $p || true; done; done < /tmp/depexts && rm -rf /tmp/depexts /tmp/prefetch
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
