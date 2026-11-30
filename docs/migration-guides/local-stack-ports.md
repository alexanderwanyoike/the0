---
title: "Local Stack Ports: This Computer Only"
description: "The Docker Compose stack publishes its ports only on 127.0.0.1"
tags: ["migration", "deployment", "docker", "local"]
order: 3
---

# Local Stack Ports: This Computer Only

The Docker Compose stack (`the0 local`) now publishes all its ports only on `127.0.0.1`. Before this change, it published them on all network interfaces.

## Who Must Act

This change is for Docker Compose installs created with `the0 local init`. Kubernetes installs do not change.

## What Changes

| Connection | After the update |
| --- | --- |
| From the computer that runs the stack | `localhost` and `127.0.0.1` continue to work |
| From other devices | Direct connections to the dashboard, the API and the other services stop. This also applies to a VPN such as Tailscale |
| From bot code through `host.docker.internal` | Connections to these ports stop with Docker Engine on Linux |
| Between the services of the stack | No change |

Bot code can use the service name and the container port, for example `http://the0-api:3000`.

## Update The Stack

`the0 local init` writes the Compose files again and sets the root admin email and password. Before you start:

- If you changed the files in `~/.the0/compose/`, save a copy of them. After step 2, apply your changes again, but keep the new port settings. If you changed a database or storage password, make sure that you apply this change before step 3. The existing data uses that password.
- Have your current root admin email and password ready. If you use a different email, the API creates a second root admin, and your bots stay with the first one.

Then do these steps:

1. Update the CLI.
2. Run `the0 local init` in the same mode as before, with your current root admin email and password.

   For prebuilt images:

   ```bash
   the0 local init --email you@example.com --password 'your-password'
   ```

   For a source install, also update your clone of the repository. Without `--source`, the stack changes to prebuilt images:

   ```bash
   the0 local init --source /path/to/the0 --email you@example.com --password 'your-password'
   ```

3. Start the stack:

   ```bash
   the0 local start
   ```

4. For hot reload, also run `the0 local dev`. Do not skip step 3, because `the0 local dev` does not update the documentation service.

5. If you started Adminer with Docker Compose, create its container again, because `the0 local start` does not update it:

   ```bash
   docker compose -f ~/.the0/compose/docker-compose.yml -p the0 --profile dev up -d adminer
   ```

## Check The Ports

```bash
docker ps --filter label=com.docker.compose.project=the0 --format '{{.Names}} {{.Ports}}'
```

Each published port must start with `127.0.0.1:`. Ports without `->` are not published.

With Docker Engine on Linux, also use version 28.0.0 or later. See [Docker Engine Versions](../deployment/docker-compose#docker-engine-versions).
