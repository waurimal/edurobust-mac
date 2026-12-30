# -*- coding: utf-8 -*-
"""분석 정의 → jamovi/*.a.yaml, *.r.yaml, *.u.yaml, 0000.yaml, NAMESPACE.  python tools/make_yaml.py"""
import os, json
R = os.path.dirname(os.path.dirname(os.path.abspath(__file__))); J = os.path.join(R, 'jamovi'); VER = '0.3.2'
q = lambda s: json.dumps(s, ensure_ascii=False)
def wr(p, s): open(p, 'w', encoding='utf-8', newline='\n').write(s)
# 옵션: (이름, 종류, 제목, 추가)  종류: var vars bool num int str list code
num = lambda n, t, f='': (n, t, 'number', f)
def T(n, t, *c, vis=None): return dict(k='Table', n=n, t=t, c=c, vis=vis)
def I(n, t, w, h, vis=None): return dict(k='Image', n=n, t=t, w=w, h=h, vis=vis)
def H(n, t=''): return dict(k='Html', n=n, t=t)
tx = lambda n, t: (n, t, 'text', ''); it = lambda n, t: (n, t, 'integer', '')
pv = lambda n='p', t='p': (n, t, 'number', 'zto,pvalue')
EST = [num('est', '추정값'), num('se', '표준오차'), num('lo', '하한'), num('hi', '상한')]
exec(open(os.path.join(R, 'tools', 'defs.py'), encoding='utf-8').read())
for a in A:
    a['o'].append(('apa', 'bool', '논문용 결과(APA)', False)); a['r'].append(dict(k='Html', n='apaout', t='논문용 결과(APA)', vis='(apa)'))
DATA = json.load(open(os.path.join(R, 'tools', 'datasets.json'), encoding='utf-8'))

def opt(o):
    n, k, t, x = o
    s = f'    - name: {n}\n'
    if k.startswith('hidden'):
        return s + ('      type: Bool\n      hidden: true\n      default: false\n' if k == 'hiddenb' else "      type: String\n      hidden: true\n      default: ''\n")
    s += f'      title: {q(t)}\n'
    if k in ('var', 'varz', 'varn', 'varid'):
        sug, per = {'var': ('[continuous, ordinal]', '[numeric]'), 'varz': ('[nominal, ordinal]', '[factor, numeric]'), 'varn': ('[nominal, ordinal]', '[factor, numeric]'), 'varid': ('[id, nominal, ordinal]', '[factor, numeric, id]')}[k]
        return s + f'      type: Variable\n      suggested: {sug}\n      permitted: {per}\n      default: null\n'
    if k == 'vars': return s + '      type: Variables\n      suggested: [continuous, ordinal, nominal]\n      permitted: [numeric, factor]\n      default: null\n'
    if k == 'bool': return s + f'      type: Bool\n      default: {str(x).lower()}\n'
    if k in ('num', 'int'): return s + f"      type: {'Number' if k == 'num' else 'Integer'}\n      default: {x[0]}\n      min: {x[1]}\n      max: {x[2]}\n"
    if k == 'strd': return s + f"      type: String\n      default: {q(x)}\n"
    if k == 'str': return s + "      type: String\n      default: ''\n"
    if k == 'list': return s + '      type: List\n      options:\n' + ''.join(f'        - name: {a}\n          title: {q(b)}\n' for a, b in x) + f'      default: {x[0][0]}\n'

def res(r):
    s = f"    - name: {r['n']}\n      title: {q(r['t'])}\n      type: {r['k']}\n"
    if r.get('vis'): s += f"      visible: {r['vis']}\n"
    if r['k'] == 'Html': return s + ('' if r.get('vis') else '      visible: false\n')
    if r['k'] == 'Image': return s + f"      width: {r['w']}\n      height: {r['h']}\n      renderFun: .{r['n']}\n"
    s += '      rows: 0\n      columns:\n'
    for n, t, ty, f in r['c']:
        s += f'        - name: {n}\n          title: {q(t)}\n          type: {ty}\n' + (f'          format: {f}\n' if f else '')
        if n in ('lo', 'hi'): s += '          superTitle: "95% 신뢰구간"\n'
    return s

def ui(a):
    v = [o for o in a['o'] if o[1].startswith('var')]; rest = [o for o in a['o'] if not o[1].startswith(('var', 'hidden'))]
    code = any(o[0] == 'code' for o in a['o'])
    s = f"title: {q(a['t'])}\nname: {a['n']}\njus: '3.0'\nstage: 0\ncompilerMode: tame\n" + ('events:\n  update: ./dageditor::update\n' if code else '') + 'children:\n'
    if v:
        s += '- type: VariableSupplier\n  persistentItems: ' + ('true' if a['n'] in ('multiverse', 'sens', 'ivsens', 'assume') else 'false') + '\n  stretchFactor: 1\n  children:\n'
        for n, k, t, _ in v:
            s += f'  - type: TargetLayoutBox\n    label: {q(t)}\n    children:\n    - type: VariablesListBox\n      name: {n}\n      isTarget: true\n' + ('' if k == 'vars' else '      maxItemCount: 1\n')
    if code:
        s += '- type: LayoutBox\n  stretchFactor: 1\n  children:\n  - type: CustomControl\n    name: syntax\n    stretchFactor: 1\n    events:\n      creating: ./dageditor::editor_creating\n'
    s += '- type: LayoutBox\n  margin: large\n  children:\n'
    for n, k, t, _ in rest:
        s += {'label': f'  - type: Label\n    label: {q(t)}\n', 'bool': f'  - type: CheckBox\n    name: {n}\n', 'list': f'  - type: ComboBox\n    name: {n}\n' + ('    enable: (cluster)\n' if n in ('psmodel', 'scope') else ''),
              'strd': f'  - type: TextBox\n    name: {n}\n    format: string\n    width: large\n',
              'str': f'  - type: TextBox\n    name: {n}\n    format: string\n    width: ' + ('largest' if n in ('excl',) else 'large') + '\n'}.get(k, f'  - type: TextBox\n    name: {n}\n    format: number\n')
    return s

for a in A:
    wr(f"{J}/{a['n']}.a.yaml", f"---\nname: {a['n']}\ntitle: {q(a['t'])}\nmenuGroup: EduRobust\nversion: '{VER}'\njas: '1.2'\ndescription:\n    main: {q(a['d'])}\noptions:\n    - name: data\n      type: Data\n" + ''.join(opt(o) for o in a['o'] if o[1] != 'label') + '...\n')
    wr(f"{J}/{a['n']}.r.yaml", f"---\nname: {a['n']}\ntitle: {q(a['t'])}\njrs: '1.1'\nitems:\n" + ''.join(map(res, a['r'])) + '...\n')
    wr(f"{J}/{a['n']}.u.yaml", ui(a))
s = f"---\ntitle: 신뢰할 수 있는 양적연구 (EduRobust)\nname: edurobust\nversion: {VER}\njms: '1.0'\nauthors:\n  - 곽현석\nmaintainer: 곽현석\ndate: '2026-12-29'\ntype: R\nminApp: 2.7.0\ndescription: {q('「신뢰할 수 있는 양적연구 with jamovi & EduRobust 모듈」의 실습용 모듈.')}\nanalyses:\n"
for a in A:
    s += f"  - title: {q(a['t'])}\n    name: {a['n']}\n    ns: edurobust\n    category: analyses\n    menuGroup: EduRobust\n    menuSubgroup: {a['sub']}\n    menuTitle: {q(a['t'])}\n    description: {q(a['d'])}\n"
s += 'datasets:\n' + ''.join(f"  - name: {q(d['name'])}\n    path: {d['path']}\n    description: {q(d['desc'])}\n    tags:\n      - {q(d['tag'])}\n" for d in DATA) + '...\n'
wr(f'{J}/0000.yaml', s)
wr(f'{R}/NAMESPACE', 'exportPattern("^[[:alpha:]]+")\n' + ''.join(f"\nexport({a['n']}Class)\nexport({a['n']}Options)\n" for a in A))
print('ok', len(A))
