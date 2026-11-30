import sys
sys.path.insert(0, 'src')
import MowImports as MI

code = """
alice.name = "Alice";
"""

tokens = MI.Tokenize(code, "test.mow")
for t in tokens:
    print(f"{t.type:20} | {t.value:15} | aux={t.aux}")
