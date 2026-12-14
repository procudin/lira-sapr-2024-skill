"""Чтение имён в таблицах стандартных стальных профилей из локальной базы ЛИРА."""
from pathlib import Path
import argparse
import json
import os
import struct
import sys
from loadplan import require

FAMILIES = {
    "square": (1018, "Tubing", "gnkv_2012.profiles.srt"),
    "rectangular": (1018, "Tubing", "gnpr_2012.profiles.srt"),
    "pipe": (1014, "Pipe", "truba2.profiles.srt"),
}


def names(family):
    require(family in FAMILIES, "Выберите profile square, rectangular или pipe")
    public = Path(os.environ.get("PUBLIC", r"C:\Users\Public"))
    base = Path(os.environ.get("LIRA24_CATALOG", public / "Documents" / "LIRA SAPR" / "DataBase"))
    path = base / FAMILIES[family][2]
    require(path.is_file() and 56 <= path.stat().st_size <= 16_000_000, f"Нужна локальная таблица {path}")
    blob = path.read_bytes()
    require(blob.startswith(b"LiraWin steel Sortament ver. 1.6"), "Неизвестный формат сортамента")
    count, width = struct.unpack_from("<II",blob,34)
    start, _, stop = struct.unpack_from("<III",blob,44)
    require(0<count<=100_000 and 0<width<=256 and 56<=start<stop<=len(blob)
            and start+count*width==stop, "Не совпали границы списка профилей")
    items=[blob[i:i+width].split(b"\0",1)[0].decode("cp1251").strip() for i in range(start,stop,width)]
    require(len(set(items))==count and all(x and all(c.isdigit() or c in " x,." for c in x) for x in items),
            "Нестандартные или повторяющиеся имена профилей")
    return items


def steel(i,family,shape,color):
    options=names(family)
    require(shape in options,f"Профиль {shape!r} не найден. Получите точное имя через profiles.py {family}")
    kind,section,file=FAMILIES[family]
    line=(f" Section = {section}  MatId = STL  File  = |{file}|  Shape = |{shape}|"
          "   NEL:0 Iter:0 Uli:0 DS1:1 ")
    return [i,kind,color,"",line,"","","",""]


if __name__=="__main__":
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument("family",choices=FAMILIES)
    p.add_argument("--prefix",default="")
    a=p.parse_args()
    try:
        items=[x for x in names(a.family) if x.startswith(a.prefix)]
        print(json.dumps(dict(status="ok",file=FAMILIES[a.family][2],count=len(items),names=items)))
    except (OSError,ValueError,TypeError,struct.error) as error:
        print(json.dumps(dict(status="failed",message=str(error))))
        sys.exit(1)
