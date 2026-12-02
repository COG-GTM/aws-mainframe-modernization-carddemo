# syntax=docker/dockerfile:1
# One image recipe for every service (ADR-0011): multi-stage Maven build -> JRE 21, non-root.
#   docker build --build-arg SERVICE=auth-service -t carddemo/auth-service .
FROM maven:3.9-eclipse-temurin-21 AS build
ARG SERVICE
# Restricted networks: e.g. https://maven-central.storage-download.googleapis.com/maven2/
ARG MAVEN_MIRROR_URL=
WORKDIR /src
COPY . .
RUN --mount=type=cache,target=/root/.m2,sharing=locked \
    set -eu; \
    test -n "${SERVICE}"; \
    settings=""; \
    if [ -n "${MAVEN_MIRROR_URL}" ]; then \
      case "${MAVEN_MIRROR_URL}" in https://*) ;; *) echo "MAVEN_MIRROR_URL must use https://" >&2; exit 1;; esac; \
      printf '<settings><mirrors><mirror><id>mirror</id><mirrorOf>central</mirrorOf><url>%s</url></mirror></mirrors></settings>' \
        "${MAVEN_MIRROR_URL}" > /tmp/settings.xml; \
      settings="-s /tmp/settings.xml"; \
    fi; \
    mvn -B -q ${settings} -pl "${SERVICE}" -am package -DskipTests; \
    cp "${SERVICE}/target/${SERVICE}.jar" /app.jar

FROM eclipse-temurin:21-jre
RUN useradd --system --uid 10001 --user-group --no-create-home --shell /usr/sbin/nologin carddemo
COPY --from=build /app.jar /app/app.jar
# batch-service datasets volume mount point (ADR-0010); a new named volume takes this ownership.
RUN mkdir -p /var/lib/carddemo/datasets && chown 10001:10001 /var/lib/carddemo/datasets
USER 10001
ENTRYPOINT ["java", "-XX:MaxRAMPercentage=75", "-jar", "/app/app.jar"]
