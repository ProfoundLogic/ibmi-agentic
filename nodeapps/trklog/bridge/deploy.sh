#!/bin/bash
# Deploy the Db2 bridge to the IBM i: ~/trklog-node-bridge of the SSH user.
# Copies bridge.js + package.json over the `ssh dev` connection, then installs
# idb-pconnector (npm) unless node_modules is already there.
#   bridge/deploy.sh            deploy / refresh
#   TRKLOG_BRIDGE_DIR=dir ...   another directory under the user's home
set -euo pipefail
HERE="$(cd "$(dirname "$0")" && pwd)"
DIR="${TRKLOG_BRIDGE_DIR:-trklog-node-bridge}"
ssh dev "mkdir -p ~/$DIR"
ssh dev "cat > ~/$DIR/bridge.js" < "$HERE/bridge.js"
ssh dev "cat > ~/$DIR/package.json" < "$HERE/package.json"
ssh dev "export PATH=/QOpenSys/pkgs/bin:\$PATH; cd ~/$DIR && if [ ! -d node_modules/idb-pconnector ]; then npm install --no-audit --no-fund >/dev/null 2>&1 || npm install --no-audit --no-fund; fi; node -e \"require('idb-pconnector'); console.log('bridge ready in ' + process.cwd())\""
