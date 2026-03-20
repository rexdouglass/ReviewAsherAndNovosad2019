#!/usr/bin/env bash
set -euo pipefail

cat <<'EOF'
Candidate Internet Archive lookups for the retired OMMS portal:
  https://web.archive.org/web/2015/http://omms.nic.in/Home/Citizens/SanctionedProjects
  https://web.archive.org/web/2015/http://omms.nic.in/Home/Citizens/HabitationConnectivity
  https://web.archive.org/web/2015/http://omms.nic.in/Home/Citizens/CompletedRoads
  https://web.archive.org/web/2015/http://omms.nic.in/Home/Citizens/PhysicalProgress

The original raw CSV scrape bundle is still treated as unavailable unless a cached mirror turns up.
EOF
