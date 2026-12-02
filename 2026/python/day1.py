from math import prod
import sys
from collections import Counter

def main():
    input = sys.argv[1]

    with open(input) as file:
        counter = Counter(file)

        most_common = (int(i) for i, _ in counter.most_common(3))
        result_3_most_common = prod(most_common, start=1)
        print(f"{result_3_most_common=}")

        less_common = (int(i) for i, _ in counter.most_common()[:-3-1:-1])
        result_3_less_common = prod(less_common, start=1)
        print(f"{result_3_less_common=}")

if __name__ == "__main__":
    main()
