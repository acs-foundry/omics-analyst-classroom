# Ficha técnica IT — Omics Atelier Classroom (v2)

## Arquitectura
- **Dos contenedores** vía `compose.servidor.yml`:
  1. `caddy` (`caddy:2-alpine`): único servicio que publica puertos (`80/tcp`, `443/tcp`). Termina TLS y exige clave de clase (`OAC_CLASS_KEY` → cookie `HttpOnly; Secure; SameSite=Lax`, HTTP `403` sin cookie).
  2. `app` (`omics-atelier-classroom:v2`): API FastAPI + pool de 4 workers R (`OA_PROFILE=classroom`), usuario no root `1000:1000`, `read_only: true`, `cap_drop: [ALL]`, `no-new-privileges:true`. Solo escribe en el volumen `oac_sessions` (`/data/sessions`) y `tmpfs` `/tmp`.

## Modos TLS (`OAC_TLS_MODE`)
- `auto`: Let's Encrypt automático (requiere 80/443 accesibles).
- `ficheros`: certificado y clave proporcionados por la institución.
- `proxy`: TLS terminado en proxy/WAF institucional (`trusted_proxies` configurado).
- `local`: CA interna autofirmada para pruebas locales.

## Límites y datos
- Subida máxima: `20 MB` (`.csv`, `.tsv`, `.txt`, `.xlsx`).
- Sesiones anónimas efímeras con limpieza interna cada 12 h (sin cron ni tareas en el host).
- Sin datos personales ni de pacientes; sin credenciales externas ni salidas a internet en tiempo de ejecución.

## Recursos estimados (60 alumnos)
- `6 vCPU`, `8 GB RAM`, `40 GB` disco (medida de referencia M16-14a pendiente de confirmar con R6).

## Operación
- Despliegue / actualización: `./scripts/desplegar.sh <imagen.tar> <usuario@host> <ruta>` (D5: `docker save | ssh docker load`, sin credenciales GitHub en la VM).
- Parada: `docker compose -f compose.servidor.yml down`.
