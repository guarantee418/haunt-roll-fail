# The rankings' Bird tier icon (2026-12-18, asked for: the tiers' suit icons without their card): the bird suit traced from the
# medallion in the corner of the Leder Card Library's Bird Crossbow (https://ledercards.netlify.app/cards/root/en-US/card-crossbowbird.webp),
# teal with a dark outline and white talons like the map's clearing suit icons. Usage: python3 bird-suit-icon.py <that card> <out.webp>
import sys
from PIL import Image, ImageFilter
import numpy as np
from scipy import ndimage
i=Image.open(sys.argv[1]).convert('RGB')
c=i.crop((20,20,135,135)).resize((920,920),Image.LANCZOS)
a=np.asarray(c).astype(int); lum=a.mean(2)
R=340
yy,xx=np.mgrid[:920,:920]; inside=((yy-460)**2+(xx-460)**2)<(R**2)
dk=(lum<100)&inside
dk=ndimage.binary_opening(dk,iterations=3)
lab,n=ndimage.label(dk); sizes=ndimage.sum(dk,lab,range(1,n+1)); keep=np.isin(lab,1+np.argmax(sizes))
filled=ndimage.binary_fill_holes(keep); holes=filled&~keep
def I(x): return Image.fromarray((x*255).astype('uint8')).filter(ImageFilter.GaussianBlur(2)).point(lambda v:255 if v>128 else 0)
F=I(filled); K=I(keep); H=I(holes)
out=Image.new('RGBA',F.size,(0,0,0,0))
out.paste(Image.new('RGBA',F.size,(26,26,26,255)),(0,0),F.filter(ImageFilter.MaxFilter(9)).filter(ImageFilter.GaussianBlur(1.5)))
out.paste(Image.new('RGBA',F.size,(57,170,170,255)),(0,0),K.filter(ImageFilter.MinFilter(5)).filter(ImageFilter.GaussianBlur(1.5)))
out.paste(Image.new('RGBA',F.size,(240,240,240,255)),(0,0),H.filter(ImageFilter.MinFilter(5)).filter(ImageFilter.GaussianBlur(1.5)))
out=out.crop(out.getbbox()); out.thumbnail((120,120),Image.LANCZOS); out.save(sys.argv[2], quality=92)
