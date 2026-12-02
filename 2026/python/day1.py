from functools import reduce
from math import prod
import sys
from collections import Counter

def main():
    input = sys.argv[1]

    with open(input) as file:
        counter = Counter(file)
        result: int = prod((int(i) for i, _ in counter.most_common(3)), start=1)
        print(result)

if __name__ == "__main__":
    main()
