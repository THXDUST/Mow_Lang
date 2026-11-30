import sys
sys.path.insert(0, '/Users/fenix/projects/PYTHON/MowLang/src')
import mowlang as ml

code = 'LIST x = [1, 2, 3]; x[0] = 99;'
tokens = ml.Tokenize(code)
ml.Tokens = tokens
ml.GLOBALS["LINES"] = code.split('\n')

for i, t in enumerate(tokens):
    print(f'{i}: {t.type:20s} {str(t.aux)[:20] or str(t.value)[:20]}')
