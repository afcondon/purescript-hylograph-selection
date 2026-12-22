#!/usr/bin/env python3
"""Hylograph 2.0: drop the element-kind argument from fold calls.

    forEach "dots" Circle items key template   ->   forEach "dots" items key template

and the same for forEachP, forEachWithGUP and fromTree. A fold now finds its
items by its name alone. Only a call whose second argument is a constructor
(Circle, E.Circle, HATS.Group) is rewritten; anything else is left for the
compiler to point at.

    python3 tools/migrate-hats-2.py [--check] <file or directory>...

--check prints what would change and writes nothing.
"""
import pathlib
import re
import sys

NAME = r'(?:"(?:[^"\\]|\\.)*"|\([^()\n]*(?:\([^()\n]*\)[^()\n]*)*\)|[A-Za-z_][\w\'.]*)'
CALL = re.compile(
    r'\b((?:[A-Z]\w*\.)*(?:forEach|forEachP|forEachWithGUP|fromTree))'
    r'(\s+)(' + NAME + r')(\s+)((?:[A-Z]\w*\.)*[A-Z]\w*)(?=\s)'
)


def migrate(text):
    return CALL.sub(lambda m: m.group(1) + m.group(2) + m.group(3), text)


def files(arguments):
    for argument in arguments:
        path = pathlib.Path(argument)
        if path.is_dir():
            for found in sorted(path.rglob('*.purs')):
                if not {'.spago', 'output', 'node_modules'} & set(found.parts):
                    yield found
        else:
            yield path


def main():
    arguments = sys.argv[1:]
    check = '--check' in arguments
    changed = 0
    for path in files(a for a in arguments if a != '--check'):
        before = path.read_text()
        after = migrate(before)
        if after != before:
            changed += 1
            print(f'{"would change" if check else "changed"}  {path}')
            if not check:
                path.write_text(after)
    print(f'{changed} file(s)')


if __name__ == '__main__':
    main()
