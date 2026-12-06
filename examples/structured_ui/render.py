#!/usr/bin/env python3
"""Load an assembly-generated retained tree and render it on a terminal."""
import argparse
from dataclasses import dataclass, field
from pathlib import Path


@dataclass
class Node:
    kind: str
    text: str
    handler: str
    children: list["Node"] = field(default_factory=list)


def load_tree(data: bytes) -> Node:
    if not data.startswith(b"OFUI1"):
        raise ValueError("invalid UI data header")
    position = 5
    roots = []
    stack = []

    def string():
        nonlocal position
        end = data.find(b"\0", position)
        if end < 0:
            raise ValueError("unterminated UI string")
        result = data[position:end].decode("utf-8")
        position = end + 1
        return result

    while position < len(data):
        tag = data[position]
        position += 1
        if tag == 1:
            node = Node(string(), string(), string())
            (stack[-1].children if stack else roots).append(node)
            stack.append(node)
        elif tag == 0 and stack:
            stack.pop()
        else:
            raise ValueError("invalid UI node/end record")
    if stack or len(roots) != 1:
        raise ValueError("UI data must contain one complete root")
    return roots[0]


def render(root: Node, ansi: bool = True) -> str:
    lines = []

    def visit(node, depth):
        label = node.kind
        if node.text:
            label += f": {node.text}"
        if node.handler:
            label += f" [onClick={node.handler}]"
        if ansi:
            label = f"\033[1;36m{label}\033[0m"
        lines.append("  " * depth + label)
        for child in node.children:
            visit(child, depth + 1)

    visit(root, 0)
    return "\n".join(lines) + "\n"


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("data", type=Path)
    parser.add_argument("--plain", action="store_true")
    args = parser.parse_args()
    print(render(load_tree(args.data.read_bytes()), not args.plain), end="")


if __name__ == "__main__":
    main()
