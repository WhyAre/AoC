from pathlib import Path

import z3

from day07 import At, Between, Offset, parse

# === Solving ==================================================================


def locate(lines: list[str], target: str) -> str:
  solver = z3.Solver()
  pos: dict[str, tuple[z3.ArithRef, z3.ArithRef]] = {}

  def p(name: str) -> tuple[z3.ArithRef, z3.ArithRef]:
    return pos.setdefault(name, (z3.Real(f"{name}_x"), z3.Real(f"{name}_y")))

  for instr in map(parse, lines):
    match instr:
      case At(name, x, y):
        nx, ny = p(name)
        solver.add(nx == x, ny == y)
      case Offset(name, dx, dy, src):
        (nx, ny), (sx, sy) = p(name), p(src)
        solver.add(nx == sx + dx, ny == sy + dy)
      case Between(name, a, b):
        (nx, ny), (ax, ay), (bx, by) = p(name), p(a), p(b)
        solver.add(2 * nx == ax + bx, 2 * ny == ay + by)

  assert solver.check() == z3.sat
  model = solver.model()
  tx, ty = p(target)
  return f"{model[tx]},{model[ty]}"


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
