import re, sys, itertools as it
from functools import reduce
T = []
k = 0
A = {}
LT = list('pqrstuvwxyz') + ['p%d' % i for i in range(1, 60)]
sy = {'a': '&', 'o': '|', 'i': '->', 'b': '<->'}

def tk(s):
    s = s.replace('¬', '~').replace('∧', '&').replace('∨', '|').replace('→', '->').replace('↔', '<->')
    return re.findall(r'<->|->|[~&|()]|[A-Za-z_]\w*', s)


def pf(s):
    global T, k
    T = tk(s)
    k = 0
    r = f1()
    if k < len(T):
        raise ValueError('sobrou ' + T[k])
    return r
def nx():
    global k
    k += 1
    return T[k - 1]


def pk():
    return T[k] if k < len(T) else None


def f1():
    a = f2()
    while pk() == '<->':
        nx()
        a = ('b', a, f2())
    return a

def f2():
    a = f3()
    if pk() == '->':
        nx()
        return ('i', a, f2())
    return a
def f3():
    a = f4()
    while pk() == '|':
        nx()
        a = ('o', a, f4())
    return a


def f4():
    a = f5()
    while pk() == '&':
        nx()
        a = ('a', a, f5())
    return a


def f5():
    t = pk()
    if t is None:
        raise ValueError('formula incompleta')
    nx()
    if t == '~':
        return ('n', f5())
    if t == '(':
        a = f1()
        if pk() != ')':
            raise ValueError('falta )')
        nx()
        return a
    if re.match(r'\w', t):
        return ('v', t)
    raise ValueError('simbolo ' + t)

def s(f, t=1):
    if f[0] == 'v':
        return f[1]
    if f[0] == 'n':
        return '~' + s(f[1], 0)
    r = s(f[1], 0) + ' ' + sy[f[0]] + ' ' + s(f[2], 0)
    return r if t else '(' + r + ')'
def vs(f):
    if f[0] == 'v':
        return {f[1]}
    return set().union(*[vs(x) for x in f[1:]])

def ev(f, e):
    t = f[0]
    if t == 'v':
        return e[f[1]]
    if t == 'n':
        return not ev(f[1], e)
    a, b = ev(f[1], e), ev(f[2], e)
    return {'a': a and b, 'o': a or b, 'i': (not a) or b, 'b': a == b}[t]
def subs(f, r):
    r.add(f)
    if f[0] != 'v':
        for x in f[1:]:
            subs(x, r)
    return r

def nm(t):
    t = t.strip().strip('.,;!?').strip().lower()
    return re.sub(r'\s+', ' ', t)

def at(t):
    if t not in A:
        A[t] = LT[len(A)]
    return ('v', A[t])
def tr(t):
    t = nm(t)
    for x in ('não é verdade que ', 'não é o caso que ', 'é falso que '):
        if t.startswith(x):
            return ('n', tr(t[len(x):]))
    if ' se e somente se ' in t:
        a, b = t.split(' se e somente se ', 1)
        return ('b', tr(a), tr(b))
    m = re.match(r'^se (.+?),? então (.+)$', t) or re.match(r'^se (.+?), (.+)$', t)
    if m:
        return ('i', tr(m[1]), tr(m[2]))
    if ' somente se ' in t:
        a, b = t.split(' somente se ', 1)
        return ('i', tr(a), tr(b))
    m = re.match(r'^(.+?) se (.+)$', t)
    if m:
        return ('i', tr(m[2]), tr(m[1]))
    if t.startswith('ou '):
        t = t[3:]
    if ' ou ' in t:
        return reduce(lambda x, y: ('o', x, y), [tr(x) for x in t.split(' ou ')])
    p = re.split(r' (?:e|mas) ', t)
    if len(p) > 1:
        return reduce(lambda x, y: ('a', x, y), [tr(x) for x in p])
    if t.startswith('não '):
        return ('n', tr(t[4:]))
    if ' não ' in t:
        return ('n', tr(t.replace(' não ', ' ', 1)))
    return at(t)
def cv(l):
    if re.search(r'->|[~&|→∧∨¬]', l):
        return pf(l)
    return tr(l)


def rd(ls):
    P, C = [], None
    for l in ls:
        l = l.strip()
        if not l:
            continue
        m = re.match(r'^(logo|portanto|donde|assim|conclusão|conclui-se que)[,:]?\s+(.*)$', l, re.I)
        if m:
            C = m[2]
        else:
            P.append(l)
    if C is None:
        C = P.pop()
    return P, C
def ded(P, C):
    D = {}
    for f in P:
        if f not in D:
            D[f] = ('Premissa', [])
    rel = set()
    for f in P + [C]:
        subs(f, rel)
    while C not in D:
        cur = list(D)
        new = []
        for f in cur:
            if f[0] == 'a':
                new.append((f[1], 'E&', [f]))
                new.append((f[2], 'E&', [f]))
            if f[0] == 'i':
                if f[1] in D:
                    new.append((f[2], 'MP', [f, f[1]]))
                if ('n', f[2]) in D:
                    new.append((('n', f[1]), 'MT', [f, ('n', f[2])]))
                for g in cur:
                    if g[0] == 'i' and g[1] == f[2]:
                        new.append((('i', f[1], g[2]), 'SH', [f, g]))
            if f[0] == 'o' and ('n', f[1]) in D:
                new.append((f[2], 'SD', [f, ('n', f[1])]))
        for f in cur:
            for g in cur:
                h = ('a', f, g)
                if h in rel:
                    new.append((h, 'I&', [f, g]))
        ch = 0
        for f, r, a in new:
            if f not in D:
                D[f] = (r, a)
                ch = 1
        if not ch:
            break
    if C not in D:
        return None
    nd = set()
    st = [C]
    while st:
        f = st.pop()
        if f not in nd:
            nd.add(f)
            st += D[f][1]
    o = [f for f in D if f in nd]
    n = {f: i + 1 for i, f in enumerate(o)}
    return [(n[f], f, D[f][0], [n[x] for x in D[f][1]]) for f in o]


def cj(P):
    return reduce(lambda x, y: ('a', x, y), P)
def tab(f, vv, all_=True):
    r = []
    for v in it.product([True, False], repeat=len(vv)):
        e = dict(zip(vv, v))
        r.append((v, ev(f, e)))
    return r

def show(f, vv, rows):
    print('  ' + ' '.join(vv) + ' | ' + s(f))
    for v, x in rows:
        print('  ' + ' '.join(('V' if y else 'F') for y in v) + ' | ' + ('V' if x else 'F'))

def teo(P, C):
    vv = sorted(set().union(*[vs(f) for f in P + [C]]))
    f1_ = ('i', cj(P), C)
    r1 = tab(f1_, vv)
    print('\nTeorema 1: {P1..Pn} |= C  sse  (P1 & ... & Pn) -> C e tautologia')
    print('  fórmula:', s(f1_))
    if len(r1) <= 32:
        show(f1_, vv, r1)
    t1 = all(x for _, x in r1)
    if not t1:
        for v, x in r1:
            if not x:
                print('  contra-exemplo:', ', '.join('%s=%s' % (a, 'V' if b else 'F') for a, b in zip(vv, v)))
                break
    print('  => ' + ('tautologia, argumento VALIDO' if t1 else 'nao e tautologia, argumento INVALIDO'))
    g = cj(P + [('n', C)])
    r2 = tab(g, vv)
    print('\nTeorema 2: {P1..Pn} |= C  sse  P1 & ... & Pn & ~C e insatisfatível')
    print('  fórmula:', s(g))
    if len(r2) <= 32:
        show(g, vv, r2)
    m = [v for v, x in r2 if x]
    if m:
        print('  satisfeita por:', ', '.join('%s=%s' % (a, 'V' if b else 'F') for a, b in zip(vv, m[0])))
    print('  => ' + ('insatisfatível, argumento VALIDO' if not m else 'satisfatível, argumento INVALIDO'))
    return t1
def run(ls):
    A.clear()
    P, C = rd(ls)
    print('\n' + '=' * 60)
    print('(i) Tradução')
    FP = []
    for l in P:
        f = cv(l)
        FP.append(f)
        print('  %s  ==>  %s' % (l, s(f)))
    FC = cv(C)
    print('  Logo, %s  ==>  %s' % (C, s(FC)))
    if A:
        print('  legenda:')
        for t, l in A.items():
            print('    %s = %s' % (l, t))
    print('  argumento: ' + ', '.join(s(f) for f in FP) + '  |-  ' + s(FC))
    print('\n(ii) Dedução natural (MP, MT, SH, SD, I&, E&)')
    d = ded(FP, FC)
    if d is None:
        print('  não foi possível derivar a conclusão com as 6 regras')
    else:
        for n, f, r, a in d:
            print('  %2d. %-22s %s %s' % (n, s(f), r, ','.join(map(str, a))))
        print('  => argumento VALIDO')
    print('\n(iii) Consequência lógica')
    teo(FP, FC)


EX = [
    ['Se chove então a rua fica molhada.', 'Chove.', 'Logo, a rua fica molhada.'],
    ['Se estudo então passo.', 'Não passo.', 'Logo, não estudo.'],
    ['Se chove então faz frio.', 'Se faz frio então uso casaco.', 'Logo, se chove então uso casaco.'],
    ['Ou vou ao cinema ou fico em casa.', 'Não vou ao cinema.', 'Logo, fico em casa.'],
    ['Maria estuda e João trabalha.', 'Se Maria estuda então ela passa.', 'Logo, ela passa e João trabalha.'],
    ['Se chove então a rua fica molhada.', 'A rua fica molhada.', 'Logo, chove.'],
    ['p -> q', 'q -> r', 'p', 'Logo, r'],
]


def main():
    if len(sys.argv) > 1 and sys.argv[1] == '--demo':
        for e in EX:
            run(e)
        return
    if len(sys.argv) > 1:
        run(open(sys.argv[1], encoding='utf-8').read().splitlines())
        return
    while True:
        print('\nDigite as premissas, uma por linha, e a conclusão começando com "Logo,".')
        print('Linha vazia para processar (ou "sair"):')
        ls = []
        while True:
            try:
                l = input('> ')
            except EOFError:
                return
            if l.strip().lower() == 'sair':
                return
            if not l.strip():
                break
            ls.append(l)
        if ls:
            try:
                run(ls)
            except (ValueError, IndexError) as e:
                print('erro:', e)


main()
