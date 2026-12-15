set -e
ln -sf lean memo
python3 interactive.py baseline lean
EXPERIMENT_MEMO=1 python3 interactive.py memo
python3 bench.py lean
