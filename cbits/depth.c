/* Optical and material pass at the game's native resolution.  The scene cache
   is sampled before actors and HUD are drawn, so they always stay in focus. */
#include <windows.h>
#include <math.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

extern HDC canvas;
enum { W=960, H=540, PATCH=156, SCENES=24 };
typedef struct { HDC dc; HBITMAP bmp; HGDIOBJ old; uint32_t *p; } Surface;
typedef struct { Surface plate, corners[2]; int ready, vectorFallback, originX, originY, lightX; } SceneDepth;
static SceneDepth sceneCache[SCENES];
static Surface mote;

static int surface(Surface *s,int w,int h){
    BITMAPINFO bi={0};
    bi.bmiHeader.biSize=sizeof(BITMAPINFOHEADER);
    bi.bmiHeader.biWidth=w; bi.bmiHeader.biHeight=-h;
    bi.bmiHeader.biPlanes=1; bi.bmiHeader.biBitCount=32;
    s->dc=CreateCompatibleDC(canvas);
    if(!s->dc)return 0;
    s->bmp=CreateDIBSection(s->dc,&bi,DIB_RGB_COLORS,(void**)&s->p,NULL,0);
    if(!s->bmp){DeleteDC(s->dc);s->dc=NULL;return 0;}
    s->old=SelectObject(s->dc,s->bmp);
    return 1;
}
static void release(Surface *s){
    if(!s->dc)return;
    SelectObject(s->dc,s->old); DeleteObject(s->bmp); DeleteDC(s->dc);
    memset(s,0,sizeof(*s));
}
static unsigned hash32(unsigned v){
    v^=v>>16;v*=0x7feb352du;v^=v>>15;v*=0x846ca68bu;return v^(v>>16);
}
static float unit(int x,int y,int seed){
    return (float)(hash32((unsigned)x*1241537u+(unsigned)y*79693u+(unsigned)seed*28151u)&65535)/65535.f;
}
static float sat(float f){return f<0?0:f>1?1:f;}
static float smooth(float a,float b,float t){t=sat((t-a)/(b-a));return t*t*(3-2*t);}
static float mixf(float a,float b,float t){return a+(b-a)*t;}
static float noise(float x,float y,int seed){
    int ix=(int)floorf(x),iy=(int)floorf(y);
    float u=x-ix,v=y-iy;
    u=u*u*(3-2*u); v=v*v*(3-2*v);
    return mixf(mixf(unit(ix,iy,seed),unit(ix+1,iy,seed),u),
                mixf(unit(ix,iy+1,seed),unit(ix+1,iy+1,seed),u),v);
}
static int channel(float x){return x<0?0:x>255?255:(int)(x+.5f);}
static uint32_t pixel(float r,float g,float b){
    return ((uint32_t)channel(r)<<16)|((uint32_t)channel(g)<<8)|channel(b);
}
static void over(uint32_t *p,float r,float g,float b,float opacity){
    if(opacity<=0)return;
    float a=sat(opacity),k=1-a;
    uint32_t v=*p;
    *p=((uint32_t)channel(255*a+(v>>24)*k)<<24) |
        pixel(r*a+((v>>16)&255)*k,g*a+((v>>8)&255)*k,b*a+(v&255)*k);
}
static void blend(int x,int y,int w,int h,Surface *s,int sx,int sy,int sw,int sh,int alpha){
    if(!s->dc||alpha<=0)return;
    BLENDFUNCTION op={AC_SRC_OVER,0,(BYTE)alpha,AC_SRC_ALPHA};
    AlphaBlend(canvas,x,y,w,h,s->dc,sx,sy,sw,sh,op);
}
static int bounded(int v,int cap){return v<0?0:v>=cap?cap-1:v;}
static void blurLine(const uint32_t *src,uint32_t *dst,int n,int stride,int rad){
    int rr=0,gg=0,bb=0,d=2*rad+1;
    for(int j=-rad;j<=rad;j++){
        uint32_t q=src[bounded(j,n)*stride];rr+=(q>>16)&255;gg+=(q>>8)&255;bb+=q&255;
    }
    for(int i=0;i<n;i++){
        dst[i*stride]=(uint32_t)((rr/d)<<16|(gg/d)<<8|bb/d);
        uint32_t a=src[bounded(i-rad,n)*stride],b=src[bounded(i+rad+1,n)*stride];
        rr+=(int)((b>>16)&255)-(int)((a>>16)&255);
        gg+=(int)((b>>8)&255)-(int)((a>>8)&255);
        bb+=(int)(b&255)-(int)(a&255);
    }
}
static void blur(const uint32_t *src,uint32_t *tmp,uint32_t *dst,int rad){
    for(int y=0;y<H;y++)blurLine(src+y*W,tmp+y*W,W,1,rad);
    for(int x=0;x<W;x++)blurLine(tmp+x,dst+x,H,W,rad);
}
static int vista(int scene){return scene==0||scene==10||scene==11;}
static int horizon(int scene){return vista(scene)?341:scene>=12?207:185;}
static int moonX(int scene){return scene==0?727:(scene==8||scene==19)?281:620;}
static int moonY(int scene){return scene==0?149:scene==10?191:92;}
static int moonRadius(int scene){return scene==0?101:scene==10?55:34;}

static void processPlate(Surface *plate,int scene,uint32_t *tmp,uint32_t *soft,uint32_t *bloom){
    uint32_t *raw=plate->p;
    int flat=0,samples=0;
    for(int y=276;y<387;y+=9)for(int x=130;x<840;x+=11){
        int i=y*W+x;
        flat+=(raw[i]==raw[i+1]&&raw[i]==raw[i+4]&&raw[i]==raw[i+W]);
        samples++;
    }
    int vectorFallback=flat*3>samples*2;
    sceneCache[scene].vectorFallback=vectorFallback;
    blur(raw,tmp,soft,2);
    for(int i=0;i<W*H;i++){
        uint32_t q=raw[i];
        int r=(q>>16)&255,g=(q>>8)&255,b=q&255;
        float bright=smooth(116,201,.3f*r+.59f*g+.11f*b);
        bloom[i]=pixel(r*bright,g*bright,b*bright);
    }
    blur(bloom,tmp,bloom,7);blur(bloom,tmp,bloom,9);
    float mx=moonX(scene),my=moonY(scene),radius=moonRadius(scene);
    int river=horizon(scene);
    if(!vectorFallback){
        float best=0;
        for(int yy=8;yy<river-20;yy+=6)for(int xx=12;xx<W-12;xx+=6){
            uint32_t sample=bloom[yy*W+xx];
            float warmth=(sample>>16&255)*.69f+(sample>>8&255)*.35f-(sample&255)*.04f;
            if(warmth>best){best=warmth;mx=(float)xx;my=(float)yy;}
        }
    }
    sceneCache[scene].lightX=(int)mx;
    for(int y=0;y<H;y++){
        for(int x=0;x<W;x++){
            int i=y*W+x;
            uint32_t q=raw[i],f=soft[i],gl=bloom[i];
            float r=(q>>16)&255,g=(q>>8)&255,b=q&255;
            float dx=x-mx,dy=y-my;
            float bottom=smooth(450,540,y);
            float distanceBlur=(1-smooth(river-18,river+23,y))*.69f;
            if(scene==0){
                distanceBlur*=1-.88f*(1-smooth(135,181,abs(x-766)))*smooth(53,100,y);
            }
            float dof=fmaxf(distanceBlur,bottom*.76f);
            if(!vectorFallback)dof*=.48f;
            r=mixf(r,(f>>16)&255,dof);g=mixf(g,(f>>8)&255,dof);b=mixf(b,f&255,dof);
            float halo=expf(-(dx*dx+dy*dy)/(radius*radius*5));
            float beamA=dx-dy*.51f,beamB=dx-dy*.80f;
            float width=16+fmaxf(dy,0)*.060f;
            float beam=dy>0?(expf(-beamA*beamA/(width*width))+
                              .55f*expf(-beamB*beamB/(width*width*.42f))):0;
            beam*=smooth(20,70,dy)*(1-smooth(60,330,dy));
            float air=expf(-((y-river+30)*(y-river+30))/2200.f);
            float ex=(x-480)/510.f,ey=(y-260)/335.f;
            float falloff=1-(.07f*ex*ex+.075f*ey*ey);
            float warmth=scene==6?1.3f:1;
            r=r*falloff+(gl>>16&255)*.18f+halo*9+beam*18*warmth+air*8;
            g=g*falloff+(gl>>8&255)*.15f+halo*6+beam*12+air*11;
            b=b*falloff+(gl&255)*.11f+halo*3+beam*5+air*13;
            raw[i]=pixel(r,g,b);
        }
    }
}
static uint32_t optical(uint32_t before,uint32_t after){
    float a=0;
    for(int shift=0;shift<=16;shift+=8){
        float u=(before>>shift)&255,v=(after>>shift)&255;
        float need=v>u?(v-u)/(255.01f-u):(u-v)/(u+.01f);
        a=fmaxf(a,need);
    }
    if(a<.004f)return 0;
    int alpha=channel(ceilf(255*a));a=(float)alpha/255;
    float r=(float)((after>>16)&255)-(float)((before>>16)&255)*(1-a);
    float g=(float)((after>>8)&255)-(float)((before>>8)&255)*(1-a);
    float b=(float)(after&255)-(float)(before&255)*(1-a);
    return ((uint32_t)alpha<<24)|pixel(r,g,b);
}
static void stem(Surface *s,float x,float y,float u,float v,float radius,float feather,
                 float r,float g,float b,float opacity){
    float dx=u-x,dy=v-y,len=dx*dx+dy*dy;
    int x0=bounded((int)(fminf(x,u)-radius-feather-1),PATCH);
    int x1=bounded((int)(fmaxf(x,u)+radius+feather+1),PATCH);
    int y0=bounded((int)(fminf(y,v)-radius-feather-1),PATCH);
    int y1=bounded((int)(fmaxf(y,v)+radius+feather+1),PATCH);
    for(int j=y0;j<=y1;j++)for(int i=x0;i<=x1;i++){
        float t=len>0?sat(((i-x)*dx+(j-y)*dy)/len):0;
        float ex=i-x-t*dx,ey=j-y-t*dy;
        float a=1-smooth(radius,radius+feather,sqrtf(ex*ex+ey*ey));
        over(s->p+j*PATCH+i,r,g,b,a*opacity);
    }
}
static void grow(Surface *s,int side,int seed){
    if(!surface(s,PATCH,PATCH))return;
    for(int i=0;i<26;i++){
        float base=unit(i,seed,1)*121-18;
        float h=25+unit(i,seed,2)*90;
        float lean=13+unit(i,seed,3)*30;
        float end=base-lean;
        float mid=base-lean*.32f;
        float rootY=PATCH+13,tipY=rootY-h;
        if(side){base=PATCH-base;mid=PATCH-mid;end=PATCH-end;}
        float back=unit(i,seed,9);
        float r=15+back*12,g=30+back*13,b=34+back*10;
        float rad=1.1f+back*2;
        stem(s,base,rootY,mid,rootY-h*.56f,rad,1.9f,r,g,b,.90f);
        stem(s,mid,rootY-h*.56f,end,tipY,rad*.65f,1.6f,r,g,b,.88f);
        if(i%3==0){
            float dir=side?1:-1;
            stem(s,end-dir*3,tipY+5,end+dir*2,tipY-4,2.4f,2.5f,50,54,44,.90f);
            stem(s,end,tipY-3,end+dir*3,tipY-8,.8f,1.7f,110,93,55,.55f);
        }
    }
}
static void buildMote(void){
    if(mote.dc||!surface(&mote,48,48))return;
    for(int y=0;y<48;y++)for(int x=0;x<48;x++){
        float dx=x-23.5f,dy=y-23.5f,d=dx*dx+dy*dy;
        float glow=expf(-d/95.f)*.42f+expf(-d/9.f)*.45f;
        over(&mote.p[y*48+x],255,209,124,glow);
    }
}
static int prepare(int scene,int cameraX,int cameraY){
    SceneDepth *cache=sceneCache+scene;
    if(cache->ready)return cache->ready>0;
    if(!surface(&cache->plate,W,H))return 0;
    uint32_t *scratch=(uint32_t*)malloc(4*W*H*sizeof(uint32_t));
    if(!scratch){release(&cache->plate);return 0;}
    if(!BitBlt(cache->plate.dc,0,0,W,H,canvas,0,0,SRCCOPY)){
        free(scratch);release(&cache->plate);return 0;
    }
    GdiFlush();
    uint32_t *original=scratch+3*W*H;
    memcpy(original,cache->plate.p,W*H*sizeof(uint32_t));
    processPlate(&cache->plate,scene,scratch,scratch+W*H,scratch+2*W*H);
    for(int i=0;i<W*H;i++)cache->plate.p[i]=optical(original[i],cache->plate.p[i]);
    free(scratch);
    grow(&cache->corners[0],0,scene+3);grow(&cache->corners[1],1,scene+19);
    cache->originX=cameraX;cache->originY=cameraY;
    buildMote();cache->ready=1;return 1;
}
void depth_back(int scene,int frame,int cameraX,int cameraY){
    if(scene<0||scene>=SCENES||scene==11||!prepare(scene,cameraX,cameraY))return;
    SceneDepth *cache=sceneCache+scene;
    if(!(scene>=1&&scene<=9)){
        blend(0,0,W,H,&cache->plate,0,0,W,H,235);
    }
    int ox = (scene>=1&&scene<=9) ? -(cameraX * 30 / 100) % 240 : 0;
    for(int i=0;i<12;i++){
        unsigned v=hash32((unsigned)(scene*91+i+1));
        int period=170+(int)(v%121);
        float t=(float)((frame+(int)(v%1007))%period)/period;
        int x=((cache->lightX-140+(int)((v>>9)%280)+(int)(15*t)+ox)%W+W)%W;
        int y=horizon(scene)-31+(int)((v>>17)%80)-(int)(29*t);
        int size=3+(int)(v%4);
        blend(x,y,size,size,&mote,0,0,48,48,(int)(175*sinf(t*3.141593f)));
    }
}
void depth_front(int scene,int frame,int cameraX,int cameraY){
    if(scene<0||scene>=SCENES||scene==11||!sceneCache[scene].ready)return;
    SceneDepth *cache=sceneCache+scene;
    int sx=(cameraX%960)-480,sy=bounded(cameraY,H)-340;
    int ox=-sx/34,oy=-sy/34;
    int nearY=H-PATCH+(vista(scene)?23:9);
    for(int side=0;side<2;side++){
        int x=side?W-PATCH+22:-22;
        blend(x+ox,nearY+oy,PATCH,PATCH,&cache->corners[side],0,0,PATCH,PATCH,210);
    }
    for(int i=0;i<10;i++){
        unsigned u=hash32(i+scene*58+271);
        float t=(float)((frame+(int)(u%1800))%371)/371;
        int x=(i%2?W-76:0)+(int)(u%66)+(int)(12*sinf(6.28318f*t))+ox;
        int y=110+(int)((u>>10)%370)-(int)(24*t)+oy;
        int size=5+(int)((u>>3)%16);
        blend(x,y,size,size,&mote,0,0,48,48,(int)(95*sinf(3.141593f*t)));
    }
}
