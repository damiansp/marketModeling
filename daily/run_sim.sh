N=${1:-20}
YEARS=${2:-3}
echo N: $N, YEARS: $YEARS
python3 param_searching.py --n $N --years $YEARS
