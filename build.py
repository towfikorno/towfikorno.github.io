"""Generate a fresh Quarto site from Pages CMS fields. Run from the repository root."""
from pathlib import Path
import html,json,re,shutil,subprocess,tempfile,datetime,os
from urllib.parse import urlsplit
root=Path(__file__).resolve().parent
os.chdir(root)
data={p.stem:json.loads(p.read_text(encoding='utf8')) for p in Path('content').glob('*.json')}
def check(ok,msg):
    if not ok: raise ValueError(msg)
def text(v):
    check(isinstance(v,str) and v.strip(),'Empty required field')
    return ' '.join(v.split())
def safe(v):
    return html.escape(text(v)).replace('`','&#96;').replace('{','&#123;')
import hashlib
from urllib.parse import unquote
sources={}
def media(v,cv=False):
    folder='cv' if cv else 'images'
    prefix='assets/'+folder+'/'
    check(isinstance(v,str),'Expected a media path')
    v=v.removeprefix('/')
    check(v.startswith(prefix),'Unexpected media directory: '+v)
    name=v[len(prefix):]
    for candidate in dict.fromkeys([name,unquote(name)]):
        check(candidate and not candidate.startswith('.') and not any(
            x in candidate for x in ('/',chr(92),':')) and candidate.isprintable(),'Invalid filename: '+name)
        p=Path(prefix)/candidate
        check(p.resolve().parent==root/'assets'/folder and not p.is_symlink(),'Invalid media location')
        if p.is_file(): break
    check(p.is_file(),'Missing media: '+v)
    ext=p.suffix.lower()
    with p.open('rb') as stream: b=stream.read(16)
    types={'.pdf':b'%PDF-'} if cv else {'.jpg':bytes.fromhex('ffd8'),'.jpeg':bytes.fromhex('ffd8'),'.png':bytes.fromhex('89504e470d0a1a0a'),'.webp':b'RIFF'}
    check(ext in types and b.startswith(types[ext]) and (ext!='.webp' or b[8:12]==b'WEBP'),'Wrong file format: '+v)
    # Keep the upload untouched. Use a URL-safe filename in the generated site.
    target=p if re.fullmatch(r'[A-Za-z0-9_][A-Za-z0-9_.-]*',p.name) else p.with_name(
        'upload-'+hashlib.sha256(p.name.encode()).hexdigest()[:24]+ext)
    check(sources.setdefault(target,p)==p,'Conflicting media names')
    return target.as_posix()
for k in ['linkedin','github']:
    u=urlsplit(data['identity'][k])
    check(u.scheme=='https' and u.hostname in [k+'.com','www.'+k+'.com'],k+' needs an HTTPS profile link')
check(re.fullmatch(r'[\w.+-]+@[\w.-]+\.[a-zA-Z]+',data['identity']['email']),'Invalid contact email')
def expand(s,header=False):
    def replace(m):
        page,k=m.groups()
        v=data[page][k]
        if page=='mediafiles':return media(v,k=='resume')
        return json.dumps(text(v),ensure_ascii=False) if header else safe(v)
    return re.sub(r'@@(\w+)\.(\w+)@@',replace,s)
out=Path('preview')
check(not out.exists() or (out/'.generated').exists(),'Move existing preview folder first')
with tempfile.TemporaryDirectory() as temp:
    site=Path(temp)/'site'
    site.mkdir()
    for v in data['mediafiles'].values():
        p=Path(media(v,v==data['mediafiles']['resume']))
        (site/p.parent).mkdir(exist_ok=True,parents=True)
        shutil.copy(sources[p],site/p)
    posts=site/'posts'
    posts.mkdir()
    style=Path('article-style.yml').read_text(encoding='utf8').replace("cover.src = 'cover.webp';","cover.src = document.querySelector('meta[name=articlecover]').content; cover.alt = document.querySelector('meta[name=articlealt]').content;")
    style=re.sub('^author: .*',lambda _: 'author: '+json.dumps(text(data['identity']['name']),ensure_ascii=False),style)
    (posts/'_metadata.yml').write_text(style,encoding='utf8')
    slugs=[]
    for f in Path('articles').glob('*.json'):
        d=json.loads(f.read_text(encoding='utf8'))
        if d.get('publish') is not True:continue
        slug=re.sub('[^a-z0-9]+','-',f.stem.lower()).strip('-')
        check(slug and slug not in slugs,'Use unique article filenames with Latin letters')
        slugs.append(slug)
        folder=posts/slug
        folder.mkdir()
        pic=Path(media(d['cover']))
        shutil.copy(sources[pic],folder/pic.name)
        date=datetime.date.fromisoformat(d['date'][:10]).isoformat()
        header={'title':text(d['title']),'description':text(d['description']),'date':date,'categories':[text(d['topic'])],'image':pic.name,'image-alt':text(d['alt']),'draft':False,'resources':[pic.name]}
        meta=''.join(k+': '+json.dumps(v,ensure_ascii=False)+'\n' for k,v in header.items())
        meta+='header-includes: |\n  <meta name="articlecover" content="'+pic.name+'">\n  <meta name="articlealt" content="'+safe(d['alt'])+'">\n'
        body='\n'.join('<p>'+safe(p)+'</p>' for p in re.split(r'\n\s*\n',d['article']) if p.strip())
        (folder/'index.qmd').write_text('---\n'+meta+'---\n\n```{=html}\n<section>'+body+'</section>\n```\n',encoding='utf8')
    for p in Path('templates').iterdir():
        s=p.read_text(encoding='utf8')
        if p.suffix=='.qmd':
            _,h,b=s.split('---\n',2)
            if p.name=='insights.qmd' and not slugs:
                h=re.sub('listing:.*?# MTI sharing',' # MTI sharing',h,flags=re.S)
                b=b.replace('::: {#essays}\n:::','New articles will appear here.')
            s='---\n'+expand(h,True)+'---\n'+expand(b)
        else:s=expand(s,p.suffix=='.yml')
        (site/p.name).write_text(s,encoding='utf8')
    subprocess.run(['quarto','render'],cwd=site,check=True)
    dist=site/'_site'
    for k in ['index','about','research','projects','insights','cv','contact','experience']:
        s=(dist/(k+'.html')).read_text(encoding='utf8')
        check('@@' not in s and len(s)>500,k+' failed validation')
    for v in data['mediafiles'].values():
        p=Path(media(v,v==data['mediafiles']['resume']))
        check((dist/p).is_file(),'Missing rendered asset '+str(p))
    for slug in slugs:
        check((dist/'posts'/slug/'index.html').stat().st_size>500,'Missing article')
    if out.exists():shutil.rmtree(out)
    shutil.copytree(dist,out)
    (out/'.generated').touch()
    print('Preview ready in preview/index.html')
