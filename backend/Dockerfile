# Portable image: no native modules, no build toolchain. `node:sqlite` is a
# Node builtin, so there is nothing to compile and nothing to recompile when
# Node is upgraded mid-study.
FROM node:24-slim

ENV NODE_ENV=production
WORKDIR /app

# Workspace manifests first, so dependency installs cache across code changes.
COPY package.json package-lock.json ./
COPY shared/package.json ./shared/
COPY backend/package.json ./backend/
COPY extension/package.json ./extension/

RUN npm ci --omit=dev --workspace @switching-costs/shared --workspace @switching-costs/backend

# The backend imports @switching-costs/shared from dist, so shared is built here.
COPY shared ./shared
RUN npm install --no-save typescript@^5.7.2 \
  && npx tsc -p shared/tsconfig.json \
  && npm uninstall --no-save typescript

COPY backend ./backend

# Database and backups live on mounted volumes so the image stays stateless.
# BOTH MOUNTS MUST BE ON AN ENCRYPTED VOLUME — see README, "Encryption at rest".
VOLUME ["/data", "/backups"]
ENV DATABASE_PATH=/data/study.db \
    BACKUP_DIR=/backups \
    CONFIG_PATH=/app/backend/config/remote-config.json \
    PORT=8787 \
    HOST=0.0.0.0

EXPOSE 8787

# Run as the unprivileged node user.
RUN mkdir -p /data /backups && chown -R node:node /data /backups /app
USER node

HEALTHCHECK --interval=30s --timeout=5s --start-period=10s \
  CMD node -e "fetch('http://127.0.0.1:'+(process.env.PORT||8787)+'/healthz').then(r=>process.exit(r.ok?0:1)).catch(()=>process.exit(1))"

CMD ["node", "backend/src/server.ts"]
