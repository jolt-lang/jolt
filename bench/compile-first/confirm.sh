set -e
ln -sf lean narrow
bash large.sh narrow cold warm
for i in 1 2 3; do
  bash large.sh baseline script warm
  bash large.sh lean script warm
done
