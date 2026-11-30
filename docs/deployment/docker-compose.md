---
title: "Docker Compose"
description: "Deploy the0 platform with Docker Compose"
tags: ["deployment", "docker", "self-hosted"]
order: 1
---

# Docker Compose Deployment

Docker Compose provides the fastest path to a running the0 platform. The `the0` CLI manages the full stack with a single command, making it ideal for local development, evaluation, and small self-hosted deployments.

## Prerequisites

Before starting, ensure your system meets these requirements:

- **Docker** 20.10 or later with the **Compose** plugin (included with Docker Desktop)
- **the0 CLI** ([install guide](/the0-cli/installation))
- At least **4GB RAM** available for containers
- At least **20GB disk space** for images and volumes

Verify your Docker installation:

```bash
docker --version
docker compose version
```

## Quick Start

Initialize and start all services:

```bash
# Initialize and configure the local root admin
the0 local init --email you@example.com --password testuse123

# Start all services
the0 local start
```

If you omit `--email` or `--password`, `the0 local init` prompts interactively. For source builds, pass `--source /path/to/the0`.

Initial startup takes several minutes as images are built. Subsequent starts are much faster.

Once running, access the platform at:

| Service | URL | Description |
|---------|-----|-------------|
| Frontend | http://localhost:3001 | Web dashboard |
| API | http://localhost:3000 | REST API |
| Documentation | http://localhost:3002 | Platform docs |
| MinIO Console | http://localhost:9001 | Object storage admin |

MinIO credentials: `the0admin` / `the0password`

Sign in at `http://localhost:3001/login` with the configured root admin.

To rotate the local root admin password, run:

```bash
the0 local reset-admin-password new-password
```

The command updates `THE0_ADMIN_PASSWORD` in `~/.the0/compose/.env` and restarts `the0-api`. The root admin email and password are managed by configuration, not by the UI.

If the API does not start, inspect `the0 local logs api`; password policy validation happens in the API at startup. See [Root Admin Configuration](./admin-bootstrap) for the full flow.

## Service Architecture

The Docker Compose configuration starts these services:

### Infrastructure Services

**PostgreSQL** (port 5432) stores user accounts, bot definitions, and configuration. The database initializes automatically with required schemas.

**MongoDB** (port 27017) stores runtime state, job queues, and execution logs. The bot runner and scheduler services use MongoDB for coordination.

**NATS** (port 4222) provides event streaming between services. JetStream is enabled for durable message delivery.

**MinIO** (ports 9000, 9001) provides S3-compatible object storage for bot code packages, execution logs, and artifacts. The bundled image is [Silo](https://github.com/pgsty/silo) (`pgsty/silo`), a maintained fork of MinIO community edition, because upstream MinIO no longer publishes images. See [Bundled Object Store: MinIO to Silo](../migration-guides/bundled-object-store-silo).

### Application Services

**the0-api** (port 3000) handles REST API requests, user authentication, and bot management. It publishes events to NATS for the runtime services.

**the0-frontend** (port 3001) serves the web dashboard. It communicates with the API for all operations.

**the0-docs** (port 3002) serves the platform documentation.

**bot-runner** executes realtime bots. It uses a reconciliation loop to compare desired state (from MongoDB) with running containers and makes corrections. Bots run in isolated Docker containers with resource limits.

**bot-scheduler** manages scheduled bot execution. It monitors cron schedules from MongoDB and triggers bot executions when due. Requires NATS for receiving schedule events from the API.

## Network Access

The stack publishes all its ports only on `127.0.0.1`. Use `localhost` or `127.0.0.1` on the computer that runs the stack. Other devices cannot open the dashboard, the API or the other services directly, also over a VPN such as Tailscale.

Connections between the services do not use the published ports.

### Update An Existing Install

An existing install keeps its old port settings until you update the CLI and write the Compose files again. Run `the0 local init` in the same mode as before. For a source install, add `--source /path/to/the0`. Without `--source`, `init` changes a source install to prebuilt images.

Then run `the0 local start`. For hot reload, run `the0 local dev` after that. Do not run only `the0 local dev`, because it does not update the documentation service.

### Bot Access To The Stack

With Docker Engine on Linux, bot code that uses `host.docker.internal` cannot connect to these ports. Use the service name and its container port, for example `http://the0-api:3000`.

### Docker Engine Versions

With Docker Engine on Linux before version 28.0.0, devices on the same local network segment can connect to ports that are published on `127.0.0.1`. Use version 28.0.0 or later. See the [Docker port publishing documentation](https://docs.docker.com/engine/network/port-publishing/).

## Management Commands

The CLI provides commands for common operations:

```bash
# Start all services
the0 local start

# Stop all services
the0 local stop

# Restart with fresh builds
the0 local restart

# View logs (all services)
the0 local logs

# View logs for specific service
the0 local logs api

# Follow logs in real time
the0 local logs -f api

# Check service health
the0 local status

# Set local root admin credentials and restart the API
the0 local admin set --email you@example.com

# Rotate the configured local root admin password
the0 local reset-admin-password new-password
```

For development with hot reload:

```bash
# Start with hot reload enabled for frontend and API
the0 local dev
```

## Configuration

The compose configuration is managed by the CLI at `~/.the0/compose/`. Key environment variables:

### Database Configuration

```yaml
environment:
  POSTGRES_DB: the0_oss
  POSTGRES_USER: the0
  POSTGRES_PASSWORD: the0_password  # Change in production
```

### API Configuration

```yaml
environment:
  JWT_SECRET: your-super-secret-jwt-key-change-this-in-production
  JWT_EXPIRES_IN: 24h
  THE0_ADMIN_EMAIL: admin@example.com
  THE0_ADMIN_PASSWORD: root-admin-password
  # Serve Swagger UI at /docs and the OpenAPI spec at /docs-json. Off by
  # default when NODE_ENV is production, as it is in this stack.
  SWAGGER_ENABLED: "true"
  CUSTOM_BOT_UPLOAD_MAX_BYTES: "2147483648"
```

`CUSTOM_BOT_UPLOAD_MAX_BYTES` limits each custom bot ZIP upload to 2 GiB by
default. Set a positive integer number of bytes in `~/.the0/compose/.env` and
recreate the API container to change it. Invalid values stop API startup.
An archive larger than the limit receives HTTP 413 before it reaches object
storage. A proxy's request-body limit must also allow the archive and multipart
overhead.

Uploads use temporary disk space until object storage finishes reading them.
Allow space for concurrent uploads and monitor the API container's writable
storage. Cleanup failures are logged and preserve the original response, so
check for leftover files after a storage or filesystem incident.

::: warning API memory at deploy time
Uploads stream to disk, but the later deploy request still reads the whole ZIP
into memory for validation and frontend extraction, briefly holding about twice
the ZIP's size. A ZIP near the 2 GiB default can need around 4 GiB of host
memory when a bot is deployed from it. Keep `CUSTOM_BOT_UPLOAD_MAX_BYTES` below
half the memory you can give the API.
:::

### Storage Configuration

```yaml
environment:
  MINIO_ROOT_USER: the0admin
  MINIO_ROOT_PASSWORD: the0password  # Change in production
```

### Bot Execution Limits

Worker services accept resource limit configuration:

```yaml
environment:
  BOT_MEMORY_LIMIT_MB: "512"
  BOT_CPU_SHARES: "512"
```

## Data Persistence

Data persists in Docker volumes:

- `postgres_data` - PostgreSQL database files
- `mongo_data` - MongoDB database files
- `nats_data` - NATS JetStream state
- `minio_data` - Object storage files
- `bot_runner_data` / `bot_scheduler_data` - Runtime service state

To reset all data and start fresh:

```bash
the0 local uninstall
the0 local init --email you@example.com --password testuse123
the0 local start
```

## Backup and Restore

### Database Backup

```bash
# PostgreSQL backup
docker compose -f ~/.the0/compose/docker-compose.yml exec postgres pg_dump -U the0 the0_oss > backup.sql

# PostgreSQL restore
docker compose -f ~/.the0/compose/docker-compose.yml exec -T postgres psql -U the0 the0_oss < backup.sql
```

### Object Storage Backup

MinIO data can be backed up using the `mc` CLI or by copying the volume directly:

```bash
# Using docker cp
docker cp $(docker compose -f ~/.the0/compose/docker-compose.yml ps -q minio):/data ./minio-backup
```

## Service Configuration

### Reconciliation Intervals

The bot-runner and bot-scheduler services support configurable intervals:

```yaml
environment:
  # How often bot-runner reconciles bot state (default: 30s)
  RECONCILE_INTERVAL: "30s"
  # How often bot-scheduler checks for due schedules (default: 10s)
  CHECK_INTERVAL: "10s"
```

### NATS Configuration

NATS is optional for bot-runner (falls back to polling) but required for bot-scheduler:

```yaml
environment:
  NATS_URL: nats://nats:4222
```

## Troubleshooting

### Services Won't Start

Check container logs for errors:

```bash
the0 local logs api
the0 local logs bot-runner
the0 local logs bot-scheduler
```

### Memory Issues

Monitor container memory usage:

```bash
docker stats
```

Increase Docker's memory allocation in Docker Desktop settings if containers are being killed.

### Database Connection Failures

Verify database health:

```bash
the0 local status
```

### Clean Rebuild

If issues persist, perform a clean rebuild:

```bash
the0 local stop
docker system prune -a
docker volume prune
the0 local start
```

## Production Considerations

Docker Compose works for small production deployments with these adjustments:

1. **Change all default passwords** - Update PostgreSQL, MongoDB, MinIO, and JWT secrets
2. **Enable TLS** - Add a reverse proxy (nginx, traefik) for HTTPS termination
3. **Configure backups** - Schedule regular database and storage backups
4. **Set resource limits** - Add memory and CPU limits to all services
5. **Enable health monitoring** - Configure external monitoring for service health
6. **Restrict network access** - Infrastructure services should not be publicly accessible

For multi-node deployments or high availability requirements, consider [Kubernetes](./kubernetes).
