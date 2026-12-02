# roygbv
# 123456
from collections.abc import Iterable
import sys

waypoints = dict(
    o = 1,
    y = 2,
    g = 3,
    b = 4,
    v = 5,
    r = 6,
)

def calculate_distance(program: Iterable[str])-> int:
    current_posistion = "r"
    distance = 0
    for i in program:
        if waypoints[current_posistion] < waypoints[i]:
            distance += waypoints[i] - waypoints[current_posistion]
        else:
            distance += 6 - waypoints[current_posistion] + waypoints[i]
        current_posistion = i

    return distance


def main():
    input = sys.argv[1]

    with open(input) as file:
        program = file.readline().strip()

    normal_distance = calculate_distance(program)

    print(f"{normal_distance=}")

    rearrenged_program = sorted(program, key=lambda i: waypoints[i], reverse=True)
 
    rearrenged_distance = calculate_distance(rearrenged_program)
    print(f"{rearrenged_distance=}")

if __name__ == "__main__":
    main()
