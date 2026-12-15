set -eu
ln -sf baseline once
JOLT_AOT_TWO_STAGE=0 bash large.sh once cold warm
