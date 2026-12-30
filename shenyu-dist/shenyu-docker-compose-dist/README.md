### Run ShenYu with Docker Compose

Run the installer with Bash. For `latest`, the script downloads configuration
from `master` and creates the `shenyu-master` directory.

```bash
curl -fsSLO https://raw.githubusercontent.com/apache/shenyu/master/shenyu-dist/shenyu-docker-compose-dist/src/main/resources/install.sh
bash ./install.sh latest
cd shenyu-master
```

For a tagged release, replace `latest` with the tag including its `v` prefix
and enter `shenyu-v<version>` instead (for example, `shenyu-v2.7.2`).

Review the files in `shenyu-admin/conf` and `shenyu-bootstrap/conf`. The
Compose file requires `SHENYU_JWT_SECRETKEY`; all Admin instances in a cluster
must use the same key. From the `shenyu-master` (or `shenyu-v<version>`) project
directory, create `.env` once. The guard preserves an existing key on later
runs. Keep this file private and backed up; do not commit it.

```bash
if [ ! -f .env ]; then
  printf 'SHENYU_JWT_SECRETKEY=%s\n' "$(openssl rand -base64 48)" > .env
  chmod 600 .env
fi
docker compose -f docker-compose.yaml config --quiet
docker compose -f docker-compose.yaml up -d
```

Do not rerun the installer after editing files under `shenyu-admin/conf` or
`shenyu-bootstrap/conf`; it downloads those configuration files again.
