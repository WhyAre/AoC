import re
from dataclasses import dataclass
from pathlib import Path

import minizinc

# === Parsing ==================================================================


@dataclass(frozen=True)
class At:
  name: str
  x: int
  y: int


@dataclass(frozen=True)
class Offset:
  name: str
  dx: int
  dy: int
  src: str


@dataclass(frozen=True)
class Between:
  name: str
  a: str
  b: str


Instr = At | Offset | Between

AT = re.compile(r"(\w+) is at (-?\d+),(-?\d+)")
OFFSET = re.compile(r"(\w+) is ([+-]\d+),([+-]\d+) from (\w+)")
BETWEEN = re.compile(r"(\w+) is between (\w+) and (\w+)")


def parse(line: str) -> Instr:
  if m := AT.fullmatch(line):
    n, x, y = m.groups()
    return At(n, int(x), int(y))
  if m := OFFSET.fullmatch(line):
    n, dx, dy, src = m.groups()
    return Offset(n, int(dx), int(dy), src)
  if m := BETWEEN.fullmatch(line):
    return Between(*m.groups())
  raise ValueError(f"bad line: {line}")


# === Solving ==================================================================


def locate(lines: list[str], target: str) -> str:
  model = minizinc.Model()

  names: set[str] = set()
  for instr in map(parse, lines):
    match instr:
      case At(name, x, y):
        names.add(name)
        model.add_string(f"""
          constraint {name}_x = {x};
          constraint {name}_y = {y};
        """)
      case Offset(name, dx, dy, src):
        names.update({name, src})
        model.add_string(f"""
          constraint {name}_x = {src}_x + {dx};
          constraint {name}_y = {src}_y + {dy};
        """)
      case Between(name, a, b):
        names.update({name, a, b})
        model.add_string(f"""
          constraint 2 * {name}_x = ({a}_x + {b}_x);
          constraint 2 * {name}_y = ({a}_y + {b}_y);
        """)

  for name in names:
    model.add_string(f"var float: {name}_x; var float: {name}_y;")

  solver = minizinc.Solver.lookup("highs")
  result = minizinc.Instance(solver, model).solve()
  return f"{round(result[f'{target}_x'])},{round(result[f'{target}_y'])}"


def part1(lines: list[str]) -> str:
  return locate(lines, "SHOVEL")


def part2(lines: list[str]) -> str:
  return locate(lines, "X")


def main() -> None:
  test_lines = Path("inputs/day7.sample.txt").read_text().splitlines()
  assert part1(test_lines) == "10185,13797"

  lines = Path("inputs/day7.txt").read_text().splitlines()
  print(f"Part 1: {part1(lines)}")
  print(f"Part 2: {part2(lines)}")


if __name__ == "__main__":
  main()
