"""Сверка результатов study-hinged.json по статике шарнирного ригеля 4 м.

python -B -X utf8 tests/check_hinged.py <папка results>
Ригель вдоль +X, шарниры MY при x = 0 и 4 м, опоры стоек в узлах 1 и 5.
Нагрузки направлены вниз, реакции положительны вверх. MY положителен
при растяжении нижних волокон, QZ равна производной MY по x.
"""
import math
from pathlib import Path
import sys

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))
import check_rsn
import reactions


def reference(case, x, right):
    """Вернуть реакции из равновесия ригеля, MY и QZ из отсечения левой части."""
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
    """Сверить реакции и эпюры шарнирного ригеля при четырёх вертикальных нагрузках."""
    result = reactions.check(folder)
    if result["status"] != "ok":
        failures = [(kind, row["id"], row["errors"]) for kind in ("cases", "rsn")
                    for row in result[kind] if row["errors"]]
        raise ValueError(result["errors"] or failures or result["warnings"])
    for kind, count in (("cases", 7), ("rsn", 5)):
        ids = sorted(row["id"] for row in result[kind])
        if ids != list(range(1, count + 1)):
            raise AssertionError(f"В {kind} нужны номера от 1 до {count}, получены {ids}")
        for row in result[kind]:
            hinges = sorted((h["element"], h["section"], h["component"]) for h in row["hinges"])
            if hinges != [(2, 1, "MY"), (3, 9, "MY")]:
                raise AssertionError(f"{kind} {row['id']}. Проверьте шарниры ригеля {hinges}")
    by_case = {c["id"]: c for c in result["cases"]}
    data = check_rsn.read_table(folder, 6, range(1, 8), {})
    sections = {(0, bar, s) for bar, n in ((1, 3), (2, 9), (3, 9), (4, 3)) for s in range(1, n+1)}
    if data.keys() != sections:
        raise AssertionError(f"Неверный набор сечений в таблице 6. Отличия {data.keys() ^ sections}")
    compared = 0

    def close(tag, actual, expected):
        nonlocal compared
        # 10 кН округлены до 1,01972 тс. Ошибка до 0,5·10⁻⁵ тс даёт <5·10⁻⁵ кН
        # или кН·м (для силы в середине Mmax = PL/4, L = 4 м). Ещё 10⁻⁵ даёт
        # последний разряд CSV. Абсолютный допуск применим и у нулей эпюры.
        if not math.isclose(actual, expected, abs_tol=6e-5, rel_tol=0):
            raise AssertionError(f"{tag}: {actual} != {expected}")
        compared += 1

    for case in (2, 3, 6, 7):
        supports = {r["node"]: r["FZ"] for r in by_case[case]["reactions"]}
        if supports.keys() != {1, 5}:
            raise AssertionError(f"Загружение {case}. Ожидались опоры 1 и 5, получены {sorted(supports)}")
        ra, rb, _, _ = reference(case, 0, False)
        close((case, "RA"), supports[1], ra)
        close((case, "RB"), supports[5], rb)
        for bar in (2, 3):
            for section in range(1, 10):
                x = (bar-2)*2 + (section-1)/4
                # У силы 10 кН в общем узле КЭ 2 и 3 дают левый и правый пределы QZ.
                # Для 6 кН внутри КЭ 2 в сечении x = 1 м таблица 6 даёт левый предел.
                _, _, moment, shear = reference(case, x, right=bar == 3)
                forces = data[0, bar, section][case]
                close((case, bar, section, "MY"), forces[2], moment)
                close((case, bar, section, "QZ"), forces[3], shear)
    print(f"Проверено значений реакций, моментов и поперечных сил: {compared}")


if __name__ == "__main__":
    check(Path(sys.argv[1]))
