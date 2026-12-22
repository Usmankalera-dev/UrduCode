import re, sys, random, time
# UrduCode - Roman Urdu Programming Language by Usman Kalera
def tokenize(code):
    tokens=[]; i=0
    while i<len(code):
        c=code[i]
        if c in ' \t\r': i+=1; continue
        if c=='\n': tokens.append(('NL','\n')); i+=1; continue
        if c=='#':
            while i<len(code) and code[i]!='\n': i+=1
            continue
        if c=='"':
            j=code.index('"',i+1); tokens.append(('STR',code[i+1:j])); i=j+1; continue
        if c.isdigit():
            j=i
            while j<len(code) and (code[j].isdigit() or code[j]=='.'): j+=1
            tokens.append(('NUM',float(code[i:j]) if '.' in code[i:j] else int(code[i:j]))); i=j; continue
        if c.isalpha() or c=='_':
            j=i
            while j<len(code) and (code[j].isalnum() or code[j]=='_'): j+=1
            tokens.append(('NAME',code[i:j])); i=j; continue
        two=code[i:i+2]
        if two in ('==','!=','>=','<='): tokens.append(('OP',two)); i+=2; continue
        if c in '+-*/%=<>(),[]': tokens.append(('OP',c)); i+=1; continue
        i+=1
    tokens.append(('EOF','')); return tokens

class P:
    def __init__(s,toks): s.t=toks; s.i=0; s.env={}; s.funcs={}
    def peek(s): return s.t[s.i]
    def next(s):
        v=s.t[s.i]; s.i+=1; return v
    def expect(s,val):
        if s.peek()[1]!=val: raise SyntaxError(f"'{val}' chahiye tha, '{s.peek()[1]}' mila")
        s.next()
    def skip_nl(s):
        while s.peek()[0]=='NL': s.next()
    def run(s):
        s.skip_nl()
        while s.peek()[0]!='EOF':
            s.stmt(); s.skip_nl()
    def block(s):
        s.skip_nl()
        while s.peek()[1] not in ('khatam','warna') and s.peek()[0]!='EOF':
            s.stmt(); s.skip_nl()
    def stmt(s):
        t,v=s.peek()
        if v=='likho':
            s.next(); s.expect('('); val=s.expr(); s.expect(')'); print(val)
        elif v=='rakho':
            s.next(); name=s.next()[1]; s.expect('='); s.env[name]=s.expr()
        elif v=='agar':
            s.next(); cond=s.expr(); s.expect('to'); start=s.i
            if cond: s.block(); 
            else:
                depth=0
                while True:
                    tok=s.next()[1]
                    if tok in ('agar','jabtak','ginti','kaam','har'): depth+=1
                    if tok=='khatam':
                        if depth==0: s.i-=1; break
                        depth-=1
                    if tok=='warna' and depth==0: s.i-=1; break
            if s.peek()[1]=='warna':
                s.next()
                if cond:
                    depth=0
                    while True:
                        tok=s.next()[1]
                        if tok in ('agar','jabtak','ginti','kaam','har'): depth+=1
                        if tok=='khatam':
                            if depth==0: break
                            depth-=1
                    return
                else: s.block()
            s.expect('khatam')
        elif v=='ginti':
            s.next(); name=s.next()[1]; a=s.expr(); s.expect('se'); b=s.expr(); s.expect('tak')
            start=s.i; val=a
            while val<=b:
                s.env[name]=val; s.i=start; s.block(); val+=1
            s.expect('khatam')
        elif v=='har':
            s.next(); name=s.next()[1]; s.expect('mein'); items=s.expr(); s.expect('to')
            start=s.i
            for it in items:
                s.env[name]=it; s.i=start; s.block()
            s.expect('khatam')
        elif v=='jabtak':
            s.next(); start=s.i
            while True:
                s.i=start; cond=s.expr(); s.expect('to')
                if not cond: break
                s.block()
            depth=0
            while True:
                tok=s.next()[1]
                if tok in ('agar','jabtak','ginti','kaam','har'): depth+=1
                if tok=='khatam':
                    if depth==0: break
                    depth-=1
        elif v=='kaam':
            s.next(); name=s.next()[1]; s.expect('('); params=[]
            if s.peek()[1]!=')':
                params.append(s.next()[1])
                while s.peek()[1]==',': s.next(); params.append(s.next()[1])
            s.expect(')'); start=s.i; depth=0
            while True:
                tok=s.next()[1]
                if tok in ('agar','jabtak','ginti','kaam','har'): depth+=1
                if tok=='khatam':
                    if depth==0: break
                    depth-=1
            s.funcs[name]=(params,start)
        elif v=='wapas':
            s.next(); raise ReturnVal(s.expr())
        elif t=='NAME' and s.t[s.i+1][1]=='=':
            name=s.next()[1]; s.next(); s.env[name]=s.expr()
        else:
            s.expr()
    def expr(s):
        v=s.term()
        while s.peek()[1] in ('+','-','==','!=','>','<','>=','<='):
            op=s.next()[1]; r=s.term()
            if op=='+': v=v+r
            elif op=='-': v=v-r
            elif op=='==': v=(v==r)
            elif op=='!=': v=(v!=r)
            elif op=='>': v=(v>r)
            elif op=='<': v=(v<r)
            elif op=='>=': v=(v>=r)
            elif op=='<=': v=(v<=r)
        return v
    def term(s):
        v=s.factor()
        while s.peek()[1] in ('*','/','%'):
            op=s.next()[1]; r=s.factor()
            v=v*r if op=='*' else v/r if op=='/' else v%r
        return v
    def factor(s):
        t,v=s.next()
        if t=='NUM' or t=='STR': return v
        if v=='sach': return True
        if v=='jhoot': return False
        if v=='poocho':
            s.expect('('); q=s.expr(); s.expect(')'); return input(str(q))
        if v=='(':
            val=s.expr(); s.expect(')'); return val
        if v=='[':
            items=[]
            if s.peek()[1]!=']':
                items.append(s.expr())
                while s.peek()[1]==',': s.next(); items.append(s.expr())
            s.expect(']'); return items
        if v in ('lambai','barha','chota','adad','harf','qismat','waqt','ulta'):
            s.expect('('); a=None if s.peek()[1]==')' else s.expr(); s.expect(')')
            if v=='lambai': return len(a)
            if v=='barha': return str(a).upper()
            if v=='chota': return str(a).lower()
            if v=='adad': return float(a) if '.' in str(a) else int(a)
            if v=='harf': return str(a)
            if v=='qismat': return random.randint(1,int(a))
            if v=='waqt': return time.strftime('%H:%M:%S')
            if v=='ulta': return a[::-1]
        if v=='-': return -s.factor()
        if t=='NAME':
            if s.peek()[1]=='(':
                s.next(); args=[]
                if s.peek()[1]!=')':
                    args.append(s.expr())
                    while s.peek()[1]==',': s.next(); args.append(s.expr())
                s.expect(')')
                params,start=s.funcs[v]; saved=dict(s.env); pos=s.i
                for p,a in zip(params,args): s.env[p]=a
                s.i=start; ret=None
                try: s.block()
                except ReturnVal as r: ret=r.val
                s.i=pos; s.env=saved; return ret
            val=s.env.get(v,0)
            while s.peek()[1]=='[':
                s.next(); idx=s.expr(); s.expect(']'); val=val[int(idx)]
            return val
        return 0
class ReturnVal(Exception):
    def __init__(s,val): s.val=val
if __name__=='__main__':
    code=open(sys.argv[1],encoding='utf-8').read()
    P(tokenize(code)).run()
