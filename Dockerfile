FROM debian:testing
RUN apt-get -y update
RUN apt-get -y install build-essential ghc cabal-install clang git
RUN cabal update
COPY . /root/remotesom
WORKDIR /root/remotesom
RUN cabal install
ENTRYPOINT ["/root/.local/bin/remotesom"]
