from pathlib import Path
import pymupdf as pdf, csv, re, xml.etree.ElementTree as ET
from collections import Counter
root=Path(__file__).resolve().parent
base=root/'figures'
allfig=pdf.open()
info=[]
def export(path):
    with pdf.open(path) as doc:
        assert len(doc)==1
        pg=doc[0]
        spans=[s for b in pg.get_text('dict')['blocks'] for l in b.get('lines',[]) for s in l['spans'] if s['text'].strip()]
        mini=min(s['size'] for s in spans)
        assert not pg.get_images() and all(doc.extract_font(g[0])[3] for g in pg.get_fonts())
        svg=pg.get_svg_image(text_as_path=False)
        svg=re.sub(r'font-family="[^"]+"','font-family="Arial, Helvetica, sans-serif"',svg)
        ET.fromstring(svg)
        path.with_suffix('.svg').write_text(svg,encoding='utf8')
        pg.get_pixmap(dpi=600).save(str(path.with_suffix('.png')))
        info.append([path.stem,pg.rect.width,pg.rect.height,round(mini,3),len(spans),600])
        if path.parent==base:
            allfig.insert_pdf(doc)
        return Counter(re.sub(r'\s+','',pg.get_text()))
for name in ['Schematic','fig1_shortlist','fig2_paired','fig3_bge','fig4_architecture']:
    total=export(base/(name+'.pdf'))
    parts=sum([export(x) for x in sorted((base/'panels').glob(name+'_*.pdf'))],Counter())
    print(name,'diff',total-parts,parts-total)
assert len(info)==18
with open(root/'checks.csv','w',encoding='utf-8-sig',newline='') as f:
    csv.writer(f).writerows([['figure','width_pt','height_pt','min_font_pt','text_spans','png_dpi']]+info)
allfig.save(root/'五图合订.pdf',deflate=True,garbage=4)

