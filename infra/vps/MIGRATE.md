# Migrating Sabela Hub from AWS to netcup (Zero Downtime)

This runbook moves `sabela.datahaskell.com` from AWS (`EC2 + ALB + NAT GW + EFS`) to a single **netcup Root Server (`RS 4000 G12.5`, Manassas, VA — 12 dedicated AMD EPYC cores, 32 GB DDR5 RAM, 512 GB NVMe)** running Docker + Caddy.

## 1. Provision the netcup server
1. Order **RS 4000 G12.5** in **Manassas (US East)** with **Debian 12** or **Ubuntu 24.04 LTS**.
2. Add your SSH public key in netcup's SCP panel and verify `ssh root@<NETCUP_IP>`.
3. Create your local config file (gitignored):
   ```bash
   cp infra/vps/vps.env.example infra/vps/.env
   # Edit infra/vps/.env: set VPS_HOST, GOOGLE_CLIENT_ID, GOOGLE_CLIENT_SECRET,
   # HUB_BOOTSTRAP_ADMIN, HUB_ADMIN_CONTACT, and optional RESTIC_* backup vars.
   ```

## 2. Bootstrap the VPS
```bash
./infra/vps/bootstrap-vps.sh
```
This installs Docker, Caddy, UFW (`22/80/443`), isolated `sabela-control`/`sabela-net` Docker networks, `docker-socket-proxy`, `sabela-hub.service`, daily Docker pruning, and optional nightly `restic` backups.

## 3. Push images & seed data
1. Build and deploy both images (using public GHCR, or `--local-load` to stream straight over SSH without a registry):
   ```bash
   make hub-assets
   ./infra/vps/deploy-vps.sh --with-sabela
   # Or without pushing to GHCR:
   # ./infra/vps/deploy-vps.sh --with-sabela --local-load
   ```
2. Copy existing mutable user data from AWS EFS to the new box (run while AWS is still live):
   - From the AWS EC2 box (via SSM or a temporary S3 bucket):
     ```bash
     # On AWS box: snapshot mutable dirs to a temporary private S3 bucket
     aws s3 sync /mnt/sabela/users     s3://<tmp-bucket>/sabela-mig/users
     aws s3 sync /mnt/sabela/shares    s3://<tmp-bucket>/sabela-mig/shares
     aws s3 sync /mnt/sabela/gallery   s3://<tmp-bucket>/sabela-mig/gallery
     aws s3 cp   /mnt/sabela/allowlist s3://<tmp-bucket>/sabela-mig/allowlist
     ```
   - On the netcup box (or via your laptop with `rsync`), pull those four items into `/mnt/sabela/{users,shares,gallery,allowlist}`.
3. Refresh the curated gallery & SEO-enriched shares:
   ```bash
   ./infra/vps/vps.sh reseed
   ```
4. *(Optional, if using inline Python / Lean 4 notebooks)* Build the Python venv and Lean/Mathlib directly onto local NVMe:
   ```bash
   ./infra/vps/vps.sh build-tools
   ```

## 4. Zero-downtime DNS cutover
1. **Before switching**, lower the DNS TTL on `sabela.datahaskell.com` to `60s` (wait for old TTL to expire).
2. Test locally before flipping DNS:
   ```bash
   curl -sS --resolve sabela.datahaskell.com:80:<NETCUP_IP> http://sabela.datahaskell.com/_hub/health
   ```
3. Update the `A` record for `sabela.datahaskell.com` to `<NETCUP_IP>` (remove the AWS ALB `ALIAS`/`CNAME`).
   - Within ~15–60 seconds, Caddy automatically obtains a Let's Encrypt TLS certificate on the first HTTPS request.
   - Your existing Google OAuth redirect URI (`https://sabela.datahaskell.com/_hub/oauth/callback`) works unchanged.
4. Verify live endpoints:
   ```bash
   curl -fsS https://sabela.datahaskell.com/_hub/health
   curl -fsS https://sabela.datahaskell.com/robots.txt
   curl -fsS https://sabela.datahaskell.com/llms.txt | head -20
   curl -fsS -I https://sabela.datahaskell.com/gallery/og.png
   curl -fsS -I https://sabela.datahaskell.com/playground
   ```
   Also test signing in with Google and launching a guest GHC sandbox.

## 5. Tear down AWS (stop billing!)
Once traffic has run cleanly on netcup for 24–48 hours, delete these AWS resources in `us-east-1` so no background charges remain:
1. **Auto Scaling Group** `sabela-box` (terminates `r7i.xlarge` + 300 GB EBS volume)
2. **Application Load Balancer** `sabela-hub` + target groups (`sabela-hub`, `sabela-hub-ec2`)
3. **NAT Gateway** + release its **Elastic IP** ($36.50/mo combined!)
4. **EFS File System** `sabela-shared` + mount targets (after verifying your `restic` backup!)
5. **ECS Service/Cluster** `sabela` (if still present) and **ECR repositories** (once on GHCR)
