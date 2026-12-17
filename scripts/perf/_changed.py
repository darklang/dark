"""What a change touches, by name: the package fns and values whose declaration differs between two
commits, and the builtins whose declaration differs. Read from the source at each commit, so a
caller that only followed an edit does not count, and comments do not.

    from _changed import changed
    changed(root, "upstream/main", "my-branch")
      -> {"package": {"Darklang.Stdlib.String.trim", ...}, "builtins": {"Builtin.stringTrim", ...},
          "other": ["backend/src/LibExecution/FastOps.fs", ...]}

`other` is F# source that changed outside a builtin's declaration: work no name here covers.
Compared from the merge base, so a branch on an older main is not blamed for main's commits.
"""

import re
import subprocess

DECL = re.compile(r"^( *)let\s+([A-Za-z_]\w*)\b")
MODULE = re.compile(r"^( *)module\s+([\w.]+)\s*=\s*$")
TOP_MODULE = re.compile(r"^module\s+([\w.]+)\s*$")
BUILTIN = re.compile(r'name = fn "(\w+)" (\d+)')


def git(root, *args):
    return subprocess.run(["git", *args], cwd=root, capture_output=True, text=True).stdout


def show(root, ref, path):
    return git(root, "show", f"{ref}:{path}")


def dark_decls(text):
    """{full name: body without comment lines} for each module-level `let` in a .dark file."""
    out, stack, top = {}, [], ""
    name, indent, body = None, 0, []

    def close():
        if name:
            out[name] = "\n".join(body).strip()

    for line in text.splitlines():
        stripped = line.strip()
        if not stripped:
            continue
        lead = len(line) - len(line.lstrip(" "))
        if name and lead > indent:
            if not stripped.startswith("//"):
                body.append(line)
            continue
        close()
        name = None
        while stack and stack[-1][0] >= lead:
            stack.pop()
        if m := TOP_MODULE.match(line):
            top = m.group(1)
        elif m := MODULE.match(line):
            stack.append((lead, m.group(2)))
        elif (m := DECL.match(line)) and lead == 2 * len(stack):
            name = ".".join([top] + [s for _, s in stack] + [m.group(2)])
            indent, body = lead, [line]
    close()
    return out


def builtin_decls(text):
    """{Builtin.name: its declaration} for each builtin declared in an F# file."""
    starts = list(BUILTIN.finditer(text))
    return {f"Builtin.{m.group(1)}": text[m.start():(starts[i + 1].start() if i + 1 < len(starts) else len(text))]
            for i, m in enumerate(starts)}


def differing(before, after):
    return {n for n in before.keys() | after.keys() if before.get(n) != after.get(n)}


def changed(root, base, branch):
    since = git(root, "merge-base", base, branch).strip() or base
    files = git(root, "diff", "--name-only", since, branch).split()
    package, builtins, other = set(), set(), []
    for f in files:
        a, b = show(root, since, f), show(root, branch, f)
        if f.startswith("packages/") and f.endswith(".dark") and "/tests/" not in f:
            package |= differing(dark_decls(a), dark_decls(b))
        elif f.startswith("backend/src/") and f.endswith(".fs"):
            names = differing(builtin_decls(a), builtin_decls(b))
            builtins |= names
            rest_a, rest_b = (BUILTIN.split(x)[0] for x in (a, b))
            if not names or rest_a != rest_b:
                other.append(f)
    return {"package": package, "builtins": builtins, "other": other}


def dark_names(root, ref):
    """Every module-level package name declared in the tree at `ref`."""
    files = git(root, "ls-tree", "-r", "--name-only", ref, "packages/").split()
    names = set()
    for f in files:
        if f.endswith(".dark"):
            names |= dark_decls(show(root, ref, f)).keys()
    return names
