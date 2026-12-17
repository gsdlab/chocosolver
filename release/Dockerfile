# Build after release/package.py, using the exact same bundle as the archives.
FROM eclipse-temurin:21-jre-noble@sha256:db4cf61361c5cea7f09b6bbfecfc909f5be488e00f8fb03a17c4426df1e05a25
RUN apt-get update && apt-get install -y --no-install-recommends graphviz \
    && rm -rf /var/lib/apt/lists/* \
    && mkdir /data && chown 10001:10001 /data
COPY target/release/bundle/ /opt/clafer/
RUN chmod 755 /opt/clafer/claferc /opt/clafer/clafersg /opt/clafer/clafer-ls
ENV PATH="/opt/clafer:${PATH}"
WORKDIR /data
USER 10001:10001
CMD ["clafersg", "--help"]
