### Run ShenYu with Docker Compose

Run the installer with Bash. For `latest`, the script downloads configuration
from `master` and creates the `shenyu-master` directory.

```bash
curl -fsSLO https://raw.githubusercontent.com/apache/shenyu/master/shenyu-dist/shenyu-docker-compose-dist/src/main/resources/install.sh
bash ./install.sh latest
cd shenyu-master
```

For a tagged release, replace `latest` with the tag including its `v` prefix
and enter `shenyu-<tag>` instead.

Review the files in `shenyu-admin/conf` and `shenyu-bootstrap/conf`. The
Compose file requires `SHENYU_JWT_SECRETKEY` in the environment before it can
start Admin. For a new local installation, generate a key once and keep it
for subsequent starts. All Admin instances in a cluster must share the key.

```bash
export SHENYU_JWT_SECRETKEY="$(openssl rand -base64 48)"
docker compose -f docker-compose.yaml config --quiet
docker compose -f docker-compose.yaml up -d
```
