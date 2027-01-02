# SPDX-License-Identifier: GPL-3.0-or-later
# randprog.py SEED [known] prints a C program for randprog.cmake: integer expressions, branches, loops and switches
# over checked array indexes, so two compilers must print the same. With "known" a third of the statements are about
# objects that nobody writes, or that only look so (tools/xcc/src/lknown.lisp), and the arms that they decide.
import random,sys
seed=int(sys.argv[1]); R=random.Random(seed); KNOWN=sys.argv[2:]==['known']
T=['unsigned','int','unsigned char','signed char','unsigned short','short','unsigned long','long']
W={'unsigned':32,'int':32,'unsigned char':8,'signed char':8,'unsigned short':16,'short':16,'unsigned long':64,'long':64}
def const():
    return R.choice(['0','1','2','3','7','8','15','16','31','32','63','64','100','127','128','255','256','511','512','65535','65536','0x7fffffffu','0x80000000u','0xffffffffu','0xfffffffful','0x100000000ul','0x7ffffffffffffffful','0x8000000000000000ul','0xfffffffffffffffful'])
# the statics: name, type, initialiser, what writes it. dead: an arm that the one before it decides; uncalled: a function
# that nobody calls; by address: a call has it, byte by byte; table: an initialiser has its address; once: an arm that runs
B=T+['_Bool']
G=[(f'g{i}',R.choice(T if by=='address' else B),R.choice([const(),const(),'-1','-128','(3 - 7)',None]),by) for i,by in
    enumerate(['','','dead','dead','uncalled','address','table','once'])] if KNOWN else []
def is_init(g): return f'({g[0]} == ({g[1]}){g[2] or 0})'
def decided(g):
    return R.choice([is_init(g),is_init(g),f'(!{is_init(g)})',f'({g[0]} != ({g[1]}){g[2] or 0})',g[0],f'(!{g[0]})',
        f'({g[0]} {R.choice(["<",">","=="])} {const()})'])
class F:
    def __init__(s,k): s.k=k; s.v=[]; s.o=[]; s.d=0; s.loops=0; s.labels=0
    def var(s): return R.choice(s.v)
    def ex(s,d=0):
        r=R.random()
        if d>2 or r<.3: return R.choice([s.var()[0],s.var()[0],const()])
        a=s.ex(d+1); b=s.ex(d+1)
        c=R.randrange(13)
        U=R.choice(['unsigned','unsigned long'])
        if c<2: return f'(({U}){a} + ({U}){b})'
        if c==2: return f'(({U}){a} - ({U}){b})'
        if c==3: return f'(({U}){a} * ({U}){R.choice([b,const()])})'
        if c==4: return f'({a} & {R.choice(["1","3","7","15","31","63","255","511"])})'
        if c==5: return f'({a} {R.choice("|^&")} {b})'
        if c==6: return f'(({U}){a} >> {R.randrange(1,31)})'
        if c==7: return f'(({U}){a} << {R.randrange(1,31)})'
        if c==8: return f'(({U}){a} {R.choice("%/")} {R.choice(["3","8","10","32","255","1000"])}u)'
        if c==9: return f'(({R.choice(T)}){a})'
        if c==10: return f'({s.cond(d+1)} ? {a} : {b})'
        if c==11: return f'({s.cond(d+1)})'
        return f'm[idx({a}, 64)]'
    def cond(s,d=0):
        r=R.random()
        if r<.65 or d>2:
            a=s.ex(d+1); b=R.choice([const(),s.ex(d+1)])
            t=R.choice(['','','(int)','(unsigned)','(long)','(unsigned long)','(unsigned char)','(short)'])
            return f'({t}{a} {R.choice(["<","<=",">",">=","==","!="])} {t}{b})'
        if r<.85: return f'({s.cond(d+1)} {R.choice(["&&","||"])} {s.cond(d+1)})'
        return f'(!{s.cond(d+1)})'
    def blk(s,n,ind):
        for _ in range(n): s.st(ind)
    def known(s,ind):
        # a statement about an object that nobody writes, or that one place writes: never a read of what has no value
        p='\t'*ind; w=R.choice([v for v in s.v if v[2]])[0]; g=R.choice(G); t=R.choice(B); c=const(); k=R.randrange(19)
        q=f'(q {R.choice(["==","!=","<",">"])} {R.choice([c,const()])})'; j=f'j{ind}'; n=R.randrange(99); d=decided(g)
        if k==0: o=f'{{ {t} q; q = {c}; if ({q}) {w} = {s.ex()}; else {w} = {s.ex()}; {w} ^= q; }}'
        elif k==1: o=f'{{ {t} q; if ({s.cond()}) {{ q = {c}; if ({q}) hit({n}); {w} += q; }} else {w} = {s.ex()}; }}'
        elif k==2: o=f'{{ {t} q; for (int {j} = 0; {j} < 4; {j}++) {{ if ({j}) {w} ^= q + {j}; q = {c}; if ({s.cond()}) hit({n}); }} }}'
        elif k==3: o=f'{{ {t} q = {c}; if ({q} && {s.cond()}) {w} = {s.ex()}; else {w} += q; }}'
        elif k==4: o=f'{{ {t} q = {c}; for (int {j} = 0; {j} < 3; {j}++) {{ if ({q}) {w} = {s.ex()}; q{R.choice(["++" if t!="_Bool" else " += 1"," -= 3"," = "+s.ex()])}; }} {w} ^= q; }}'
        elif k==5: o=f'{{ {t} q; q = {c}; {t} *at = &q; if ({s.cond()}) *at = {s.ex()}; if ({q}) hit({n}); {w} ^= q; }}'
        elif k==6: o=f'{{ static {t} q = {c}; if ({q}) hit({n}); {w} ^= q;{R.choice([""," q += 3;"," if (!q) q = 5;"])} }}'
        elif k==7:
            s.labels+=1; l=f'in{s.labels}'
            o=f'{{ int {j} = 0; if ({d}) {{ hit({n}); {l}: {w} = {s.ex()}; {j}++; }} if ({j} < 1 && {s.cond()}) goto {l}; }}'
        elif k==8: o=f'switch ((unsigned){s.ex()} & 3) {{ case 0: if ({d}) {{ hit({n}); case 1: {w} = {s.ex()}; }} break; case 2: {w} ^= 9; default: ; }}'
        elif k==9: o=f'do {{ if ({d}) break; {w} = {s.ex()}; }} while (0);'
        elif k==10: o=f'for (int {j} = 0; {d}; {w} += {j}) {{ if ({j}++ > 3) break; if ({s.cond()}) continue; {w} = {s.ex()}; }}'
        elif k==11: o=f'{{ int {j} = 0; while ({d}) {{ {w} ^= {s.ex()}; if (++{j} > 3) break; }} }}'
        elif k==12: o=f'if ({d} {R.choice(["&&","||"])} ({w} = {s.ex()}, {s.cond()})) hit({n}); else {w} ^= {g[0]};'
        elif k==13: o=f'{w} = {d} ? {s.ex()} : ({w} ^= 5, {s.ex()});'
        elif k==14: o=f'{w} = ({{ {t} q; q = {c}; {q} ? {s.ex()} : {s.ex()}; }});'
        elif k==15: o=f'{w} ^= {g[0]} * {R.randrange(3,99)}ul;'
        elif k==16:
            s.labels+=1; l=f'in{s.labels}'
            o=f'do {{ if ({d}) {{ hit({n}); {l}: {w} = {s.ex()}; }} else {{ if ({s.cond()}) goto {l}; break; }} {w} ^= {s.ex()}; }} while (0);'
        elif k==17: o=f'switch ((unsigned){s.ex()} & 3) {{ case 0: if ({d}) {{ hit({n}); case 1: {w} = {s.ex()}; }} else break; {w} ^= 9; }}'
        else:
            i=R.randrange(2,len(G)); h=G[i]; v=f'({h[1]}){s.ex()}'
            o={'dead':f'if ({G[R.choice([0,i-1])][0]} != ({{0}}){{1}}) {h[0]} = {v}; else {w} += {h[0]};','uncalled':f'{w} ^= {h[0]};',
               'address':f'put(&{h[0]}, sizeof {h[0]}, {s.ex()});','table':f'if ({s.cond()}) *tab = {v};','once':f'if ({s.cond()}) {h[0]} = {v};'}[h[3]]
            if h[3]=='dead': a=next(a for a in G if o.startswith(f'if ({a[0]} ')); o=o.format(a[1],a[2] or 0)
        s.o.append(p+o)
    def st(s,ind):
        if KNOWN and R.random()<.33: return s.known(ind)
        p='\t'*ind; r=R.random(); s.d+=1
        w=[v for v in s.v if v[2]]
        if ind>4 or r<.4: s.o.append(f'{p}{R.choice(w)[0]} = {s.ex()};')
        elif r<.5: s.o.append(f'{p}m[idx({s.ex()}, {R.choice([8,16,64])})] += {R.choice(w)[0]};')
        elif r<.65:
            s.o.append(f'{p}if ({s.cond()}) {{'); s.blk(R.randrange(1,3),ind+1)
            if R.random()<.6: s.o.append(f'{p}}} else {{'); s.blk(R.randrange(1,3),ind+1)
            s.o.append(p+'}')
        elif r<.72:
            v=R.choice(w)[0]; s.o.append(f'{p}{{ int q; if ({s.cond()}) q = {s.cond()}; else q = {R.choice(["0","1","2"])}; if ({R.choice(["q","!q","q == 0","q != 0"])}) {v} = {s.ex()}; else hit({R.randrange(99)}); }}')
        elif r<.86 and s.loops<2:
            s.loops+=1; i=f'i{len(s.v)}'; t=R.choice(['int','unsigned','unsigned short','long','unsigned char','signed char'])
            lo=R.choice(['0','0','1','-3' if t in('int','long','signed char') else '2']); hi=R.choice([8,16,33,64,70,100])
            c=R.choice(['<','<=','!=']); step=R.choice(['++','++',' += 2',' += 3'])
            if c=='!=': step='++'
            s.o.append(f'{p}for ({t} {i} = {lo}; {i} {c} {hi}; {i}{step}) {{'); s.v.append((i,t,False))
            s.o.append(f'{p}\tm[idx({i}, {R.choice([8,64,hi,hi+1])} & 127)] ^= {s.ex(1)};')
            s.blk(R.randrange(1,3),ind+1)
            if R.random()<.3: s.o.append(f'{p}\tif ({s.cond()}) {R.choice(["break","continue"])};')
            s.v.pop() if s.v[-1][0]==i else None
            s.v=[x for x in s.v if x[0]!=i]
            s.o.append(p+'}'); s.loops-=1
        elif r<.95:
            t=R.choice(['unsigned','int','unsigned long','long','(char)'.strip('()'),'unsigned char','short'])
            used=set(); bits={'char':8}.get(t,W.get(t,8)); pw=max(bits,32); sg=t in('int','long','short','char')
            s.o.append(f'{p}switch (({t}){R.choice([s.ex(), "("+s.ex()+" & 15)"])}) {{')
            n=R.randrange(1,14); base=R.choice([0,0,0,-4,100,2**31-3,2**32-4,2**63-3,-2**63,2**64-5])
            dfl=R.randrange(n+2)
            for k in range(n):
                if k==dfl: s.o.append(p+'default:')
                for _ in range(R.choice([1,1,1,2,3])):
                    v=base+R.randrange(-2,14) if R.random()<.85 else R.randrange(-300,70000)
                    key=v%(1<<pw)
                    if key in used: continue
                    used.add(key)
                    lit=key if not sg else (key-(1<<pw) if key>>(pw-1) else key)
                    lit=f'{lit}ul' if lit>=0 and pw==64 and not sg else (f'{lit}u' if not sg else (f'({lit+1}l - 1)' if lit<0 else f'{lit}l'))
                    s.o.append(f'{p}case {lit}:')
                s.o.append(f'{p}\t{R.choice(w)[0]} = {s.ex(1)};' if R.random()<.7 else f'{p}\thit({R.randrange(99)});')
                if R.random()<.7: s.o.append(p+'\tbreak;')
            s.o.append(f'{p}\t;'); s.o.append(p+'}')
        else: s.o.append(f'{p}{R.choice(w)[0]} = ext({R.choice(w)[0]});')
    def make(s):
        ps=[(f'a{i}',R.choice(T),True) for i in range(3)]; s.v=list(ps)
        ls=[(f'l{i}',R.choice(T),True) for i in range(4)]
        for l in ls: s.o.append(f'\t{l[1]} {l[0]} = {s.ex(1)};'); s.v.append(l)
        s.blk(R.randrange(4,10),1)
        h=f'static unsigned long f{s.k}('+', '.join(f'{t} {n}' for n,t,_ in ps)+')'
        return h+'\n{\n'+'\n'.join(s.o)+'\n\treturn '+' ^ '.join(f'((unsigned long){v[0]} * {2*i+3}ul)' for i,v in enumerate(s.v))+';\n}\n'
print('''#include <stdio.h>
static unsigned long bad, m[128], H;
static void miss(void) { bad++; }
static void hit(int k) { H = H * 31 + k; }
static unsigned long __attribute__((noinline)) ext(unsigned long x) { return x * 0x9E3779B97F4A7C15ul >> 7; }
static inline long idx(long i, unsigned long n) { if (!(i >= 0 && (unsigned long)i < n)) { miss(); return 0; } return i; }
''')
if KNOWN:
    for n,t,c,_ in G: print(f'static {t} {n}'+(f' = {c};' if c else ';'))
    print(f'static {G[6][1]} *const tab = &g6;\nstatic void uncalled(void) {{ g4 = 77; }}')
    print('''static void __attribute__((noinline)) put(void *to, unsigned long n, unsigned long v)
{
\tfor (unsigned char *p = to; n; n--, v >>= 8) *p++ = (unsigned char)v;
}
''')
N=5
for k in range(N): print(F(k).make())
print('int main(void)\n{\n\tstatic const unsigned long in[] = {0,1,2,5,7,8,31,32,63,64,100,127,128,255,256,511,512,65535,65536,0x7ffffffful,0x80000000ul,0xfffffffful,0x100000000ul,0x7ffffffffffffffful,0x8000000000000000ul,0xfffffffffffffffful,0xfffffffffffffffeul,0x123456789abcdeful};\n\tunsigned long r = 0;\n\tfor (int i = 0; i < 28; i++) for (int j = 0; j < 28; j += 3) {')
for k in range(N): print(f'\t\tr = r * 1000003ul + f{k}(in[i], in[j], in[(i * 7 + j) % 28]);')
print('\t}\n\tfor (int i = 0; i < 128; i++) r = r * 31 + m[i];\n\tprintf("%lx %lx %lx\\n", r, bad, H);\n\treturn 0;\n}')
