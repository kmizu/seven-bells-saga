#define COBJMACROS
#define UNICODE
#include <windows.h>
#include <wincodec.h>
#include <stdio.h>
#include <math.h>
#include <stdlib.h>

extern HDC canvas;
typedef struct { HDC dc; HBITMAP bitmap; int w,h; } Picture;
static Picture portraits[3], views[12];
static Picture fieldCast[3], battleCast[3];
static IWICImagingFactory *factory;
static HDC sceneryCache;
static HDC panoCache[12];
static int cachedScene=-1,cachedX,cachedY;

static int load(Picture *p,const wchar_t *dir,const wchar_t *name){
    wchar_t path[32768];
    if(swprintf(path,sizeof(path)/sizeof(*path),L"%ls\\%ls",dir,name)<0)return 0;
    IWICBitmapDecoder *decoder=NULL;
    IWICBitmapFrameDecode *frame=NULL;
    IWICFormatConverter *conv=NULL;
    HRESULT hr=IWICImagingFactory_CreateDecoderFromFilename(factory,path,NULL,GENERIC_READ,WICDecodeMetadataCacheOnLoad,&decoder);
    if(SUCCEEDED(hr))hr=IWICBitmapDecoder_GetFrame(decoder,0,&frame);
    if(SUCCEEDED(hr))hr=IWICImagingFactory_CreateFormatConverter(factory,&conv);
    if(SUCCEEDED(hr))hr=IWICFormatConverter_Initialize(conv,(IWICBitmapSource*)frame,&GUID_WICPixelFormat32bppPBGRA,WICBitmapDitherTypeNone,NULL,0,WICBitmapPaletteTypeCustom);
    UINT w=0,h=0;
    if(SUCCEEDED(hr))hr=IWICFormatConverter_GetSize(conv,&w,&h);
    if(SUCCEEDED(hr) && w && h && w<=8192 && h<=8192){
        BITMAPINFO info={0};info.bmiHeader.biSize=sizeof(BITMAPINFOHEADER);
        info.bmiHeader.biWidth=w;info.bmiHeader.biHeight=-(int)h;info.bmiHeader.biPlanes=1;info.bmiHeader.biBitCount=32;
        BYTE *bits=NULL;
        p->bitmap=CreateDIBSection(canvas,&info,DIB_RGB_COLORS,(void**)&bits,NULL,0);
        if(bits && SUCCEEDED(IWICFormatConverter_CopyPixels(conv,NULL,w*4,w*h*4,bits))){
            p->dc=CreateCompatibleDC(canvas);
            if(p->dc){SelectObject(p->dc,p->bitmap);p->w=w;p->h=h;}
        }
    }
    if(conv)IWICFormatConverter_Release(conv);
    if(frame)IWICBitmapFrameDecode_Release(frame);
    if(decoder)IWICBitmapDecoder_Release(decoder);
    return p->dc!=NULL;
}
int art_load(const wchar_t *dir){
    HRESULT init=CoInitializeEx(NULL,COINIT_APARTMENTTHREADED);
    if(FAILED(init) && init!=RPC_E_CHANGED_MODE)return 0;
    if(FAILED(CoCreateInstance(&CLSID_WICImagingFactory,NULL,CLSCTX_INPROC_SERVER,
            &IID_IWICImagingFactory,(void**)&factory)))return 0;
    int count=load(&portraits[0],dir,L"siblings.png");
    count+=load(&portraits[1],dir,L"companions.png");
    count+=load(&portraits[2],dir,L"leila-portrait.png");
    count+=load(&fieldCast[0],dir,L"cast-field.png");
    count+=load(&fieldCast[1],dir,L"cast2-field.png");
    count+=load(&fieldCast[2],dir,L"leila-field.png");
    count+=load(&battleCast[0],dir,L"cast-battle.png");
    count+=load(&battleCast[1],dir,L"cast2-battle.png");
    count+=load(&battleCast[2],dir,L"leila-battle.png");
    const wchar_t *names[]={
        L"title.bmp",          /* 0 */
        L"town_ashbell.bmp",   /* 1: Ashbell Free City */
        L"levee.bmp",          /* 2: Ashbell Levee */
        L"pier.bmp",           /* 3: Mistria Pier */
        L"field_highland.bmp", /* 4: Mistria Highland */
        L"market.bmp",         /* 5: Galva Sunken Market */
        L"town_solaris.bmp",   /* 6: Solaris Sun-Oasis City */
        L"cloister.bmp",       /* 7: Solaris Star Cloister */
        L"gate.bmp",           /* 8: Galva Floodgate */
        L"field_sanctum.bmp",  /* 9: Abyssal Seven-Bells Sanctum */
        L"dawn.bmp",           /* 10: Epilogue */
        L"worldmap.bmp"        /* 11: Azure Ring World Map */
    };
    for(int i=0;i<12;i++)count+=load(&views[i],dir,names[i]);
    return count;
}

/* Expressive chibi animation for 5 heroes:
   who: 0=Akari, 1=Nagi, 2=Suzu, 3=Genji, 4=Leila */
int art_chibi_alpha(int who,int x,int y,int scale,int pose,int frame,int alpha){
    int size=abs(scale);
    if(who<0 || who>4 || alpha<=0)return 0;
    int bank=who/2, localWho=who%2;
    Picture *sheet=size<100?&fieldCast[bank]:&battleCast[bank];
    if(!sheet->dc)return 0;
    int cell=sheet->w/8;
    int expectedRows = (bank==2) ? 2 : 4;
    if(sheet->h!=expectedRows*cell || cell<=0)return 0;

    static const int gait[]={1,2,3,0};
    int index=0, lift=0, squashW=0, squashH=0, shiftX=0;
    int dir = scale < 0 ? -1 : 1;

    switch(pose){
    case 1: {
        int step=(frame/6)%4;
        index=gait[step];
        double ph=(frame%24)/24.0;
        double bounce=fabs(sin(ph*6.2831853));
        lift=(int)lround(bounce*4.5);
        if(bounce < 0.25){ squashW=3; squashH=-3; }
        else if(bounce > 0.78){ squashW=-2; squashH=3; }
        break;
    }
    case 5: {
        int step=(frame/4)%4;
        index=gait[step];
        double ph=(frame%16)/16.0;
        double bounce=fabs(sin(ph*6.2831853));
        lift=(int)lround(bounce*7.0);
        shiftX=dir*2;
        if(bounce < 0.28){ squashW=5; squashH=-4; }
        else if(bounce > 0.72){ squashW=-2; squashH=4; }
        break;
    }
    case 2: {
        if(frame<7){
            index=4; squashW=5; squashH=-5; shiftX=-dir*(frame/2);
        } else if(frame<13){
            index=frame<10?4:5; squashW=7; squashH=-3; shiftX=dir*4; lift=(frame-7);
        } else if(frame<26){
            index=5; int decay=26-frame; squashW=decay/3; squashH=-(decay/4); shiftX=dir*(decay/4);
        } else {
            index=7; squashW=1; squashH=-1;
        }
        break;
    }
    case 3: {
        index=6; squashW=-4; squashH=4;
        shiftX=((frame/2)%2)?4:-3;
        lift=(frame<8)?(8-frame)/2:0;
        break;
    }
    case 4: { index=7; squashW=4; squashH=-3; break; }
    case 6: {
        double ph=(frame%28)/28.0;
        double hop=sin(ph*3.14159265);
        index=(hop>0.35)?4:0;
        lift=(int)lround(hop*13.0);
        if(hop<0.15){ squashW=4; squashH=-4; }
        else if(hop>0.7){ squashW=-2; squashH=3; }
        break;
    }
    case 7: {
        index=4;
        double pulse=sin(frame*0.35);
        squashW=(int)lround(pulse*3.0);
        squashH=(int)lround(-pulse*2.0)+2;
        lift=2+(int)lround(fabs(pulse)*3.0);
        break;
    }
    case 8: {
        index=6; int pant=(frame/14)%2;
        squashW=2+pant*2; squashH=-4-pant*2;
        break;
    }
    default: {
        double b=sin((frame+who*23)*0.075);
        squashH=(int)lround(b*2.0);
        squashW=(int)lround(-b*1.0);
        break;
    }
    }

    int baseW=(size*170+50)/100;
    int width=baseW+squashW;
    int height=baseW+squashH;
    if(width<8) width=8;
    if(height<8) height=8;
    if(alpha>255) alpha=255;

    BLENDFUNCTION blend={AC_SRC_OVER,0,(BYTE)alpha,AC_SRC_ALPHA};
    AlphaBlend(canvas,x+shiftX-width/2,y-(height*92+50)/100-lift,width,height,
               sheet->dc,index*cell,(localWho*2+(scale<0))*cell,cell,cell,blend);
    return 1;
}

int art_chibi(int who,int x,int y,int scale,int pose,int frame){
    return art_chibi_alpha(who,x,y,scale,pose,frame,255);
}

static HDC getPanorama(int id){
    if(id<0 || id>=12 || !views[id].dc) return NULL;
    if(panoCache[id]) return panoCache[id];
    Picture *p=&views[id];
    HDC dc=CreateCompatibleDC(canvas);
    if(!dc) return NULL;
    HBITMAP bmp=CreateCompatibleBitmap(canvas,1920,540);
    if(!bmp){ DeleteDC(dc); return NULL; }
    SelectObject(dc,bmp);
    SetStretchBltMode(dc,HALFTONE);
    SetBrushOrgEx(dc,0,0,NULL);
    StretchBlt(dc,0,0,960,540,p->dc,0,0,p->w,p->h,SRCCOPY);
    StretchBlt(dc,1919,0,-960,540,p->dc,0,0,p->w,p->h,SRCCOPY);
    panoCache[id]=dc;
    return dc;
}

/* Scene mapping:
   0: title, 1..9: wide scrolling towns & fields, 10: dawn, 11: worldmap
   12..20: battle views for regions 1..9 */
int art_plate(int scene,int cameraX,int cameraY){
    int id=0;
    if(scene>=0 && scene<=11) id=scene;
    else if(scene>=12 && scene<=20) id=scene-11;
    Picture *p=&views[id];
    if(!p->dc)return 0;

    int isBattle = (scene>=12 && scene<=20);
    int isField  = (scene>=1 && scene<=9);

    if(!sceneryCache){
        HBITMAP bitmap=CreateCompatibleBitmap(canvas,960,540);
        if(bitmap){
            sceneryCache=CreateCompatibleDC(canvas);
            if(sceneryCache)SelectObject(sceneryCache,bitmap);
            else DeleteObject(bitmap);
        }
    }
    HDC target=sceneryCache?sceneryCache:canvas;

    if(scene==11){
        /* World Map: crisp full 960x540 */
        if(!sceneryCache || cachedScene!=scene){
            SetStretchBltMode(target,HALFTONE);
            StretchBlt(target,0,0,960,540,p->dc,0,0,p->w,p->h,SRCCOPY);
            cachedScene=scene; cachedX=0; cachedY=0;
        }
        if(sceneryCache)BitBlt(canvas,0,0,960,540,sceneryCache,0,0,SRCCOPY);
        return 1;
    }

    if(isField){
        int cam = cameraX < 0 ? 0 : cameraX > 840 ? 840 : cameraX;
        if(!sceneryCache || cachedScene!=scene || cachedX!=cam || cachedY!=0){
            HDC pano = getPanorama(id);
            if(pano){
                int hy = 272;
                int skyX = (cam * 30) / 100;
                BitBlt(target,0,0,960,hy,pano,skyX,0,SRCCOPY);
                BitBlt(target,0,hy,960,540-hy,pano,cam,hy,SRCCOPY);
            } else {
                SetStretchBltMode(target,HALFTONE);
                StretchBlt(target,0,0,960,540,p->dc,0,0,p->w,p->h,SRCCOPY);
            }
            cachedScene=scene; cachedX=cam; cachedY=0;
        }
        if(sceneryCache)BitBlt(canvas,0,0,960,540,sceneryCache,0,0,SRCCOPY);
        return 1;
    }

    int cw, ch, sx, sy;
    if(isBattle){
        cw=p->w*88/100; ch=cw*540/960;
        if(ch>p->h){ch=p->h;cw=ch*960/540;}
        sx=(p->w-cw)/2 + (cameraX-480)/12;
        sy=p->h-ch + (cameraY-340)/12;
    } else {
        cw=p->w*96/100; ch=cw*540/960;
        if(ch>p->h){ch=p->h;cw=ch*960/540;}
        sx=(p->w-cw)/2; sy=(p->h-ch)/2;
    }
    if(sx<0) sx=0; if(sx>p->w-cw) sx=p->w-cw;
    if(sy<0) sy=0; if(sy>p->h-ch) sy=p->h-ch;

    if(!sceneryCache || cachedScene!=scene || cachedX!=sx || cachedY!=sy){
        SetStretchBltMode(target,HALFTONE);SetBrushOrgEx(target,0,0,NULL);
        StretchBlt(target,0,0,960,540,p->dc,sx,sy,cw,ch,SRCCOPY);
        cachedScene=scene;cachedX=sx;cachedY=sy;
    }
    if(sceneryCache)BitBlt(canvas,0,0,960,540,sceneryCache,0,0,SRCCOPY);
    return 1;
}

void art_portrait(int who,int x,int y,int width,int opacity,int faceOnly){
    if(who<0 || who>4) return;
    Picture *p=&portraits[who/2];
    if(!p->dc)return;
    int isSingle = (who==4);
    int local = isSingle ? 0 : (who%2);
    int cell = isSingle ? p->w : (p->w/2);
    int sx=cell*local, sy=0, sw=cell, sh=p->h;
    if(faceOnly){
        sw=cell*48/100; sh=sw;
        if(who==0){ sx+=cell*31/100; sy=p->h*12/100; }
        else if(who==1){ sx+=cell*21/100; sy=p->h*12/100; }
        else if(who==2){ sx+=cell*26/100; sy=p->h*9/100; }
        else if(who==3){ sx+=cell*32/100; sy=p->h*8/100; }
        else { sx+=cell*24/100; sy=p->h*6/100; }
    }
    BLENDFUNCTION blend={AC_SRC_OVER,0,(BYTE)opacity,AC_SRC_ALPHA};
    AlphaBlend(canvas,x,y,width,width*sh/sw,p->dc,sx,sy,sw,sh,blend);
}
