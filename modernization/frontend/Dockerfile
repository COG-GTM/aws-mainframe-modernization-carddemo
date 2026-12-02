# Compose `web` service (ADR-0011): Vite build served by nginx, which also proxies /api/v1/**.
# Build context is modernization/ so the BMS and OpenAPI generators can verify their committed output.
FROM node:20.18-alpine AS build
WORKDIR /src/modernization/frontend
COPY frontend/package.json frontend/package-lock.json ./
RUN npm ci --no-audit --no-fund
COPY frontend/ ./
COPY api/ /src/modernization/api/
RUN npm run build

FROM nginx:1.27-alpine
ENV NGINX_RESOLVER=127.0.0.11
COPY frontend/nginx/log-format.conf /etc/nginx/conf.d/00-log-format.conf
COPY frontend/nginx/default.conf.template /etc/nginx/templates/default.conf.template
COPY --from=build /src/modernization/frontend/dist /usr/share/nginx/html
EXPOSE 8080
HEALTHCHECK --interval=10s --timeout=3s --retries=3 CMD wget -qO- http://127.0.0.1:8080/ >/dev/null || exit 1
