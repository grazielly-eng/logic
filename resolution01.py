import re
import sys

MAPA_OP = {"not": "~", "and": "&", "or": "|", "imp": "->", "iff": "<->"}
SIMBOLOS = {
    "!": "~",
    "¬": "~",
    "∧": "&",
    "∨": "|",
    "→": "->",
    "=>": "->",
    "↔": "<->",
    "<=>": "<->",
}
RE_TOKEN = re.compile(r"\s*(<->|<=>|↔|->|=>|→|[~!¬&∧|∨()]|[A-Za-z_]\w*|[01])")

def quebrar_tokens(expr):
    expr = expr.strip()
    pos = 0
    tokens = []
    while pos < len(expr):
        m = RE_TOKEN.match(expr, pos)
        if not m:
            raise ValueError(f"Caractere inválido em: '{expr[pos:pos+8]}'")
        tok = m.group(1)
        tokens.append(SIMBOLOS.get(tok, tok))
        pos = m.end()
        while pos < len(expr) and expr[pos].isspace():
            pos += 1
    return tokens
class LeitorFormula:
    def __init__(self, texto):
        self.tokens = quebrar_tokens(texto)
        self.idx = 0
    def atual(self):
        return self.tokens[self.idx] if self.idx < len(self.tokens) else None
    def consumir(self, esperado=None):
        tok = self.atual()
        if tok is None or (esperado and tok != esperado):
            raise ValueError(f"Esperava '{esperado}', veio '{tok}'")
        self.idx += 1
        return tok

    def ler(self):
        arvore = self.parse_iff()
        if self.atual() is not None:
            raise ValueError(f"Sobrou símbolo inesperado: '{self.atual()}'")
        return arvore

    def parse_iff(self):
        esq = self.parse_imp()
        while self.atual() == "<->":
            self.consumir()
            esq = ("iff", esq, self.parse_imp())
        return esq
    def parse_imp(self):
        esq = self.parse_or()
        if self.atual() == "->":
            self.consumir()
            return ("imp", esq, self.parse_imp())
        return esq

    def parse_or(self):
        esq = self.parse_and()
        while self.atual() == "|":
            self.consumir()
            esq = ("or", esq, self.parse_and())
        return esq
    def parse_and(self):
        esq = self.parse_not()
        while self.atual() == "&":
            self.consumir()
            esq = ("and", esq, self.parse_not())
        return esq

    def parse_not(self):
        if self.atual() == "~":
            self.consumir()
            return ("not", self.parse_not())
        return self.parse_atomo()
    def parse_atomo(self):
        tok = self.atual()
        if tok == "(":
            self.consumir()
            no = self.parse_iff()
            self.consumir(")")
            return no
        if tok in ("0", "1"):
            self.consumir()
            return ("const", int(tok))
        if tok and re.match(r"[A-Za-z_]", tok):
            self.consumir()
            return ("var", tok)
        raise ValueError(f"Expressão incompleta ou token inválido: '{tok}'")

def ler_formula(texto):
    return LeitorFormula(texto).ler()
def formatar(no, raiz=True):
    tipo = no[0]
    if tipo == "var":
        return no[1]
    if tipo == "const":
        return str(no[1])
    if tipo == "not":
        return "~" + formatar(no[1], False)
    txt = f"{formatar(no[1], False)} {MAPA_OP[tipo]} {formatar(no[2], False)}"
    return txt if raiz else f"({txt})"
def pegar_vars(no):
    if no[0] == "var":
        return {no[1]}
    if no[0] == "const":
        return set()
    vars_encontradas = set()
    for filho in no[1:]:
        vars_encontradas |= pegar_vars(filho)
    return vars_encontradas

def avaliar(no, val):
    tipo = no[0]
    if tipo == "var":
        return val[no[1]]
    if tipo == "const":
        return bool(no[1])
    if tipo == "not":
        return not avaliar(no[1], val)
    e = avaliar(no[1], val)
    d = avaliar(no[2], val)
    if tipo == "and":
        return e and d
    if tipo == "or":
        return e or d
    if tipo == "imp":
        return (not e) or d
    if tipo == "iff":
        return e == d
def regra_iff(no):
    if no[0] == "iff":
        a, b = no[1], no[2]
        return (("and", ("imp", a, b), ("imp", b, a)), "Eliminação de <->")
def regra_imp(no):
    if no[0] == "imp":
        return (("or", ("not", no[1]), no[2]), "Eliminação de ->")
def regra_dupla_neg(no):
    if no[0] == "not" and no[1][0] == "not":
        return no[1][1], "Dupla negação"

def regra_demorgan(no):
    if no[0] == "not" and no[1][0] == "and":
        a, b = no[1][1], no[1][2]
        return ("or", ("not", a), ("not", b)), "De Morgan (and)"
    if no[0] == "not" and no[1][0] == "or":
        a, b = no[1][1], no[1][2]
        return ("and", ("not", a), ("not", b)), "De Morgan (or)"


def regra_neg_const(no):
    if no[0] == "not" and no[1][0] == "const":
        return ("const", 1 - no[1][1]), "Negação de constante"

def criar_distributiva(fora, dentro):
    simb = {"and": "∧", "or": "∨"}
    s_fora, s_dentro = simb[fora], simb[dentro]
    def aplicar(no):
        if no[0] != dentro:
            return None
        esq, dir_ = no[1], no[2]
        desc = f"Distributiva ({s_dentro} sobre {s_fora})"
        if dir_[0] == fora:
            return (fora, (dentro, esq, dir_[1]), (dentro, esq, dir_[2])), desc
        if esq[0] == fora:
            return (fora, (dentro, esq[1], dir_), (dentro, esq[2], dir_)), desc
        return None

    return aplicar


REGRAS_FNN = [regra_iff, regra_imp, regra_dupla_neg, regra_demorgan, regra_neg_const]

def passo_reescrita(no, regras):
    for regra in regras:
        res = regra(no)
        if res:
            return res
    if no[0] in ("var", "const"):
        return None
    for i in range(1, len(no)):
        res = passo_reescrita(no[i], regras)
        if res:
            novo_no = no[:i] + (res[0],) + no[i + 1 :]
            return novo_no, res[1]
    return None


def aplicar_regras(no, regras, historico):
    while True:
        res = passo_reescrita(no, regras)
        if not res:
            return no
        no = res[0]
        historico.append((res[1], no))

def extrair_literal(no):
    if no[0] == "var":
        return (no[1], True)
    if no[0] == "not" and no[1][0] == "var":
        return (no[1][1], False)
    if no[0] == "const":
        return no[1]
    raise ValueError("Ainda não está em FNN: " + formatar(no))
def achatar(no, op):
    if no[0] == op:
        return achatar(no[1], op) + achatar(no[2], op)
    return [no]


def montar_conjuntos(no, fora, dentro):
    absorve = 1 if dentro == "or" else 0
    grupos = []
    for bloco in achatar(no, fora):
        lits = set()
        ignorar = False
        for item in achatar(bloco, dentro):
            lit = extrair_literal(item)
            if isinstance(lit, int):
                if lit == absorve:
                    ignorar = True
            else:
                lits.add(lit)
        if any((var, not pol) in lits for var, pol in lits):
            ignorar = True
        if not ignorar:
            grupos.append(frozenset(lits))

    unicos = list(set(grupos))
    filtrados = [g for g in unicos if not any(outro < g for outro in unicos)]
    return filtrados
def reconstruir(grupos, fora, dentro):
    neutro = 1 if fora == "and" else 0
    if not grupos:
        return ("const", neutro)
    if frozenset() in grupos:
        return ("const", 1 - neutro)

    def no_lit(lit):
        var, pol = lit
        return ("var", var) if pol else ("not", ("var", var))

    def juntar(op, itens):
        acc = itens[0]
        for prox in itens[1:]:
            acc = (op, acc, prox)
        return acc

    ordenados = sorted(grupos, key=lambda g: (len(g), sorted(g)))
    partes = [juntar(dentro, [no_lit(l) for l in sorted(g)]) for g in ordenados]
    return juntar(fora, partes)
def forma_normal(no, tipo_fn):
    fora, dentro = ("and", "or") if tipo_fn == "cnf" else ("or", "and")
    passos = []
    no = aplicar_regras(no, REGRAS_FNN, passos)
    no = aplicar_regras(no, [criar_distributiva(fora, dentro)], passos)
    simplificada = reconstruir(montar_conjuntos(no, fora, dentro), fora, dentro)
    if simplificada != no:
        passos.append(("Simplificação e ordenação", simplificada))
    return simplificada, passos


def imprimir_passos(inicio, passos):
    print(f"    {formatar(inicio)}")
    for desc, formula in passos:
        print(f"  ≡ {formatar(formula)}")
        print(f"        ↑ {desc}")


def gerar_combinacoes(qtd):
    if qtd == 0:
        yield ()
        return
    for i in range(2**qtd):
        yield tuple(bool((i >> (qtd - 1 - b)) & 1) for b in range(qtd))


def tabela_verdade(formulas, exibir=True):
    vars_todas = sorted({v for f in formulas for v in pegar_vars(f)})
    if len(vars_todas) > 16:
        raise ValueError("Muitas variáveis para gerar tabela-verdade (máx. 16).")

    cabecalho = vars_todas + [formatar(f) for f in formulas]
    larguras = [max(len(h), 1) for h in cabecalho]
    if exibir:
        print(" | ".join(h.center(w) for h, w in zip(cabecalho, larguras)))
        print("-+-".join("-" * w for w in larguras))

    iguais = True
    for vals in gerar_combinacoes(len(vars_todas)):
        atrib = dict(zip(vars_todas, vals))
        resultados = [avaliar(f, atrib) for f in formulas]
        if len(set(resultados)) != 1:
            iguais = False
        if exibir:
            linha = [("V" if x else "F") for x in list(vals) + resultados]
            print(" | ".join(c.center(w) for c, w in zip(linha, larguras)))
    return iguais


def simplificar_clausulas(clausulas, var, valor):
    novas = []
    for c in clausulas:
        if (var, valor) in c:
            continue
        restante = {lit for lit in c if lit != (var, not valor)}
        if not restante:
            return None
        novas.append(restante)
    return novas


def resolver_dpll(clausulas, modelo, nivel=0, mostrar_passos=True):
    recuo = "  " * nivel
    clausulas = [set(c) for c in clausulas]

    while True:
        unitaria = next((c for c in clausulas if len(c) == 1), None)
        if not unitaria:
            break
        (var, pol), = unitaria
        if mostrar_passos:
            print(f"{recuo}unitária: {var} = {'V' if pol else 'F'}")
        modelo[var] = pol
        clausulas = simplificar_clausulas(clausulas, var, pol)
        if clausulas is None:
            if mostrar_passos:
                print(f"{recuo}conflito")
            return None

    if not clausulas:
        return modelo

    lits = {lit for c in clausulas for lit in c}
    puro = next((lit for lit in sorted(lits) if (lit[0], not lit[1]) not in lits), None)
    if puro:
        if mostrar_passos:
            print(f"{recuo}literal puro: {puro[0]} = {'V' if puro[1] else 'F'}")
        modelo[puro[0]] = puro[1]
        return resolver_dpll(simplificar_clausulas(clausulas, *puro), modelo, nivel, mostrar_passos)

    var_escolha = sorted(lits)[0][0]
    for chute in (True, False):
        if mostrar_passos:
            print(f"{recuo}tentando {var_escolha} = {'V' if chute else 'F'}")
        prox = simplificar_clausulas(clausulas, var_escolha, chute)
        if prox is not None:
            copia_modelo = dict(modelo)
            copia_modelo[var_escolha] = chute
            res = resolver_dpll(prox, copia_modelo, nivel + 1, mostrar_passos)
            if res is not None:
                return res
        elif mostrar_passos:
            print(f"{recuo}  conflito")
    return None


def checar_sat(arvore, mostrar_passos=True):
    fnc_arvore, _ = forma_normal(arvore, "cnf")
    clausulas = montar_conjuntos(fnc_arvore, "and", "or")
    print(f"FNC: {formatar(fnc_arvore)}")

    if frozenset() in clausulas:
        print("Cláusula vazia encontrada -> INSATISFATÍVEL.")
        return None
    if not clausulas:
        print("Sem cláusulas (sempre verdadeira) -> SATISFATÍVEL.")
        return {}

    desc_clausulas = []
    for c in clausulas:
        itens = [("" if pol else "¬") + v for v, pol in sorted(c)]
        desc_clausulas.append("{" + ", ".join(itens) + "}")
    print("Cláusulas:", ", ".join(desc_clausulas))

    print("Rodando DPLL:")
    modelo = resolver_dpll(clausulas, {}, 1, mostrar_passos)
    if modelo is None:
        print("-> INSATISFATÍVEL")
        return None

    for v in pegar_vars(arvore):
        if v not in modelo:
            modelo[v] = False

    assert avaliar(arvore, modelo), "falha: valoração não satisfez a fórmula"
    vals_str = ", ".join(f"{v}={'V' if x else 'F'}" for v, x in sorted(modelo.items()))
    print("-> SATISFATÍVEL:", vals_str)
    return modelo


def verificar_equivalencia(s1, s2):
    a = ler_formula(s1)
    b = ler_formula(s2)
    print(f"\nA = {formatar(a)}\nB = {formatar(b)}")
    print("\n--- Equivalência por forma normal ---")

    achou_igual = False
    for modo, rotulo in (("cnf", "FNC"), ("dnf", "FND")):
        fa, pa = forma_normal(a, modo)
        fb, pb = forma_normal(b, modo)
        print(f"\n[A -> {rotulo}]")
        imprimir_passos(a, pa)
        print(f"\n[B -> {rotulo}]")
        imprimir_passos(b, pb)
        if fa == fb:
            print(f"\nMesma {rotulo}: {formatar(fa)}")
            achou_igual = True
            break
        print(f"\n{rotulo}(A) = {formatar(fa)} | {rotulo}(B) = {formatar(fb)}")

    if achou_igual:
        print("Resultado algébrico: EQUIVALENTES")
    else:
        print("Resultado algébrico: formas diferentes (checar tabela-verdade)")

    print("\n--- Tabela-verdade ---")
    ok = tabela_verdade([a, b])
    print("Tabela-verdade:", "EQUIVALENTES" if ok else "NÃO equivalentes")
    return ok


def rodar_fnc(texto):
    no = ler_formula(texto)
    res, passos = forma_normal(no, "cnf")
    print(f"\nFNC de {formatar(no)}:")
    imprimir_passos(no, passos)
    print(f"\nFinal (FNC): {formatar(res)}")
    assert tabela_verdade([no, res], exibir=False)
    return res


def rodar_fnd(texto):
    no = ler_formula(texto)
    res, passos = forma_normal(no, "dnf")
    print(f"\nFND de {formatar(no)}:")
    imprimir_passos(no, passos)
    print(f"\nFinal (FND): {formatar(res)}")
    assert tabela_verdade([no, res], exibir=False)
    return res


def rodar_sat(texto):
    no = ler_formula(texto)
    print(f"\nFórmula: {formatar(no)}")
    return checar_sat(no)


MENU = """
= Lógica Proposicional =
1 - Equivalência (formas normais + tabela-verdade)
2 - Forma Normal Conjuntiva (FNC)
3 - Forma Normal Disjuntiva (FND)
4 - Satisfatibilidade (SAT / DPLL)
5 - Testes de exemplo
0 - Sair
Opção: """


def testes_exemplo():
    verificar_equivalencia("p -> q", "~q -> ~p")
    verificar_equivalencia("p <-> q", "(p & q) | (~p & ~q)")
    verificar_equivalencia("p | q", "p & q")
    rodar_fnc("(p -> q) & (q -> r)")
    rodar_fnd("(p | q) & (r | ~s)")
    rodar_sat("(p -> q) & p & ~q")
    rodar_sat("(p | q) & (~p | r) & (~q | ~r)")
def main():
    if len(sys.argv) > 1 and sys.argv[1] == "--demo":
        testes_exemplo()
        return
    while True:
        try:
            op = input(MENU).strip()
            if op == "0":
                break
            if op == "1":
                verificar_equivalencia(input("Fórmula A: "), input("Fórmula B: "))
            elif op == "2":
                rodar_fnc(input("Fórmula: "))
            elif op == "3":
                rodar_fnd(input("Fórmula: "))
            elif op == "4":
                rodar_sat(input("Fórmula: "))
            elif op == "5":
                testes_exemplo()
        except ValueError as err:
            print("Erro:", err)
        except (EOFError, KeyboardInterrupt):
            break


if __name__ == "__main__":
    main()
