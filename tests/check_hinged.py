"""Сверка результатов study-hinged.json по статике шарнирного ригеля 4 м.

python -B -X utf8 tests/check_hinged.py <папка results>
Учебная модель в метрах и кН. Принимаем округление при переводе кН в тс
и обратно через входной текст решателя и CSV.
"""
import math
from pathlib import Path
import sys

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))
import check_rsn
import reactions


def reference(case, x, right):
    """Сила и её статический момент относительно левой опоры на отрезке [0,x]."""
    def load_to(t, include=True):
        if case == 2:  # 5 кН/м по всему пролёту
            return 5*t, 5*t*t/2
        if case in (3, 6):
            force, a = (10, 2) if case == 3 else (6, 1)
            return (force, force*a) if t > a or (include and t == a) else (0, 0)
        if case == 7:  # от 2 до 6 кН/м на [2.25, 3.75], интеграл линейной функции
            a, k = 2.25, 4/1.5
            z = min(1.5, max(0, t-a))
            force = 2*z + k*z*z/2
            return force, a*force + z*z + k*z**3/3
        raise ValueError(case)

    total, moment = load_to(4)
    rb = moment/4
    ra = total - rb
    load, first = load_to(x, right)
    return ra, rb, ra*x - (x*load-first), ra-load


def check(folder):
    result = reactions.check(folder)
    if result["status"] != "ok":
        raise ValueError(result["errors"] or result["warnings"])
    by_case = {c["id"]: c for c in result["cases"]}
    data = check_rsn.read_table(folder, 6, range(1,8), {})
    compared = 0

    def close(tag, actual, expected):
        nonlocal compared
        if not math.isclose(actual, expected, abs_tol=0.00006, rel_tol=0):
            raise AssertionError(f"{tag}: {actual} != {expected}")
        compared += 1

    for case in (2, 3, 6, 7):
        supports = {r["node"]: r["FZ"] for r in by_case[case]["reactions"]}
        ra, rb, _, _ = reference(case, 0, False)
        close((case, "RA"), supports[1], ra)
        close((case, "RB"), supports[5], rb)
        for bar in (2, 3):
            for section in range(1,10):
                x = (bar-2)*2 + (section-1)/4
                _, _, moment, shear = reference(case, x, bar == 3)
                forces = data[0,bar,section][case]
                close((case, bar, section, "MY"), forces[2], moment)
                # В точке сосредоточенной силы внутри КЭ есть два предела Q.
                if case != 6 or x != 1:
                    close((case, bar, section, "QZ"), forces[3], shear)
    print(f"Проверено значений реакций, моментов и поперечных сил: {compared}")


if __name__ == "__main__":
    check(Path(sys.argv[1]))
