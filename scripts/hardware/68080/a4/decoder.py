"""Independent Apollo INT row extraction. No opForge code or listing input."""
from hashlib import sha256
from pathlib import Path
from xml.etree import ElementTree
from zipfile import ZipFile

ODS = "3fc5226984993c1107ebc335832164808df874de1051ea913f7858c6798d5b7b"
ROWS = {"MOVZ.B": 72, "MOVEX.W": 64, "MOVEX.L": 65}
CANDIDATE = "8bd00b595d6960c900ae31f4c412997cc5477d219416df6ccb54beffa755fb8b"
READER = "ae166daa5f3becaddb143e29336b88165fb93132662f814d225bcb07c4a67f4a"
# Offsets in the pinned file, distinct from segment offsets or runtime PCs.
READER_START = 0xB86E
LOAD_AT = {"MOVZ.B": 4, "MOVEX.W": 34, "MOVEX.L": 64}


def require(condition, message):
    if not condition:
        raise ValueError(message)


def repeat(node, kind):
    return int(next((v for k, v in node.items() if k.endswith("}number-" + kind + "-repeated")), 1))


def integer_rows(path):
    require(sha256(path.read_bytes()).hexdigest() == ODS, "Different decoder workbook")
    with ZipFile(path) as archive:
        doc = ElementTree.fromstring(archive.read("content.xml"))
    table, = (t for t in doc.findall(".//{*}table")
              if any(k.endswith("}name") and v == "INT" for k, v in t.items()))
    index = 1
    for row in table.findall(".//{*}table-row"):
        if index in ROWS.values():
            cells = []
            for cell in row:
                if cell.tag.endswith(("}table-cell", "}covered-table-cell")):
                    value = "".join(cell.itertext()).strip()
                    cells.extend([value] * min(38, repeat(cell, "columns")))
            yield index, cells
        index += repeat(row, "rows")
        if index > max(ROWS.values()):
            break


def derive(path):
    words = {}
    for number, c in integer_rows(Path(path)):
        op = c[4]
        require(ROWS.get(op) == number, f"INT {number} mnemonic")
        require(c[15] == "nEA" and c[22:24] == ["0", "Reg-B"]
                and c[26:32] == ["D", "0", "A", "A", "B", "B"], f"{op} layout")
        prefix = "".join(c[5:15])
        suffix = "".join(c[32:38])
        require(len(prefix) == 10 and len(suffix) == 6 and set(prefix + suffix) <= {"0", "1"},
                f"{op} fixed bits")
        # EA = mode 011 (postincrement), register 100 (A4).
        # W2 = 0, Reg-B 001 (D1), direction 0, reserved 0, AA=BB=00, opcode.
        w1 = int(prefix + "011100", 2)
        w2 = int("0" + "001" + "00" + "0000" + suffix, 2)
        words[op] = f"{w1:04X} {w2:04X}"
    require(words.keys() == ROWS.keys(), "Missing INT rows")
    return words


def candidate_reader(path, words):
    binary = Path(path).read_bytes()
    require(sha256(binary).hexdigest() == CANDIDATE, "Different dir080 Hunk")
    reader = binary[READER_START:READER_START+80]
    require(sha256(reader).hexdigest() == READER, "Unexpected reader sequence")
    for op, pos in LOAD_AT.items():
        raw = bytes.fromhex(words[op])
        require(reader[pos:pos+4] == raw and binary.count(raw) == 1, f"{op} candidate site")
    return reader
