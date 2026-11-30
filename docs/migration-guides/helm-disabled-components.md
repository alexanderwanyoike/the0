---
title: "Helm Chart: Disabled Components"
description: "The Helm chart removes the resources of components that your values disable"
tags: ["migration", "deployment", "kubernetes", "helm"]
order: 4
---

# Helm Chart: Disabled Components

Chart 0.20.0 and earlier ignore `the0Frontend.enabled: false` and `the0Docs.enabled: false`. Later charts obey these values. If your values already contain one of them, the upgrade removes that component.

The default values do not change. If all your components are enabled, you do not need to act.

## Who Must Act

Find the values that your release uses:

```bash
helm get values the0 --namespace the0 --all -o yaml
```

Also examine the values files that you will use for the upgrade. A null or empty value has the same effect as `false`. The command does not show a null value, so a value that is missing from its output is also disabled.

Read the next section if one of these values is disabled:

- `the0Frontend.enabled`
- `the0Docs.enabled`
- `the0Api.enabled`
- `minio.enabled`

## What Changes

| Value set to `false` | Removed from the release |
| --- | --- |
| `the0Frontend.enabled` | The frontend Deployment, Service and NodePort Service |
| `the0Docs.enabled` | The docs Deployment, Service and NodePort Service |
| `the0Api.enabled` | The API NodePort Service. Earlier charts already omit the Deployment and Service |
| `minio.enabled` | The MinIO NodePort Service. Earlier charts already omit the Deployment and Service |

In this table, a NodePort Service is the separate Service with a name that ends in `-external`. The chart creates these Services only if `externalServices.enabled` is `true`.

If `ingress.enabled` is `true`, the Ingress also changes:

- It has no paths to the `frontend`, `docs`, `api` or `minio` service when that component is disabled.
- The chart omits a host that has no paths left.
- The chart does not create the Ingress if no hosts are left.
- Paths to other service names do not change.
- Requests to a removed path or host can match a different path or a wildcard host.
- The `ingress.tls` entries do not change. If the upgrade removes a host that you no longer use, also remove that host from `ingress.tls`.

If you disable the frontend, the web app is not available. The API and bots continue to work. The CLI and MCP clients also continue to work if they use the API URL directly. You make API keys in the web app, so make the keys that you need before you upgrade. The frontend and docs do not store data, so the upgrade does not remove data.

## Before You Upgrade

To keep the frontend or the docs, remove the `enabled: false` value or set it to `true`:

```yaml
the0Frontend:
  enabled: true
the0Docs:
  enabled: true
```

If you use `helm upgrade --reuse-values`, you must set the value to `true`. If you only remove it from your values file, Helm continues to use the old value.

If a component must stay disabled, make sure that no other resource uses its Services. An example is an Ingress that is not part of the chart.

If your own Service has the same name as a disabled component's Service, such as `the0-minio`, the chart's Ingress no longer sends traffic to it. Make your own Ingress for that Service.

## Upgrade

```bash
helm repo update
helm upgrade the0 the0/the0 --namespace the0 -f values.yaml
```

Then make sure that the release has only the components that you want:

```bash
kubectl get deploy,svc,ingress --namespace the0
```

## Rolling Back

To get the frontend or docs back, set its `enabled` value to `true` and upgrade again. You do not need an earlier chart.

::: warning Do not enable MinIO to get its NodePort Service back
If you use external storage, keep `minio.enabled: false`. If you set it to `true`, the platform uses the bundled store and not your external storage.
:::
