"""Compare functions/methods of two clumpy trees by AST (ignores formatting and comments)."""
import ast, sys
A, B = sys.argv[1], sys.argv[2]
items = [l.split(":") for l in sys.argv[3:]]
def funcs(path):
    t = ast.parse(open(path).read()); out = {}
    for n in ast.walk(t):
        if isinstance(n, ast.ClassDef):
            for m in n.body:
                if isinstance(m, ast.FunctionDef): out[n.name + "." + m.name] = m
        elif isinstance(n, ast.FunctionDef) and n.name not in out: out.setdefault(n.name, n)
    return out
for f, name in items:
    fa, fb = funcs(f"{A}/{f}"), funcs(f"{B}/{f}")
    if name not in fa or name not in fb: print(f"{f}:{name} missing in", "A" if name not in fa else "B"); continue
    da = ast.dump(fa[name].body if False else ast.Module(body=[s for s in fa[name].body if not (isinstance(s, ast.Expr) and isinstance(s.value, ast.Constant))], type_ignores=[]))
    db = ast.dump(ast.Module(body=[s for s in fb[name].body if not (isinstance(s, ast.Expr) and isinstance(s.value, ast.Constant))], type_ignores=[]))
    print(f"{f}:{name}", "IDENTICAL" if da == db else "DIFFERS")
