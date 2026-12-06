/* All artwork is constructed in a 960 x 540 coordinate space.  Scenery is
   baked once per scene; reflections, signal lights and the cast move over it. */
#include <windows.h>
#include <math.h>
#include <stdint.h>

extern HDC canvas;
typedef unsigned long Color;
typedef struct { HDC dc; double x,y,s; int mirror; } Ink;
#define POINTS(...) (const int[]){__VA_ARGS__}
#define SHAPE(g,c,...) shape(g,c,POINTS(__VA_ARGS__),sizeof(POINTS(__VA_ARGS__))/sizeof(int)/2)

static COLORREF rgb(Color c) { return RGB((c>>16)&255,(c>>8)&255,c&255); }
static int px(Ink g,double x){return (int)lround(g.x+(g.mirror?-x:x)*g.s);}
static int py(Ink g,double y){return (int)lround(g.y+y*g.s);}
static void paint(Ink g,Color c){
    SelectObject(g.dc, GetStockObject(DC_BRUSH));
    SelectObject(g.dc, GetStockObject(NULL_PEN));
    SetDCBrushColor(g.dc,rgb(c));
}
static void shape(Ink g,Color c,const int *xy,int count){
    POINT p[64];
    for(int i=0;i<count;i++){p[i].x=px(g,xy[2*i]);p[i].y=py(g,xy[2*i+1]);}
    paint(g,c);Polygon(g.dc,p,count);
}
static void rect(Ink g,Color c,double x,double y,double w,double h){
    RECT r={px(g,x),py(g,y),px(g,x+w),py(g,y+h)};
    if(r.left>r.right){LONG tmp=r.left;r.left=r.right;r.right=tmp;}
    SetDCBrushColor(g.dc,rgb(c)); FillRect(g.dc,&r,(HBRUSH)GetStockObject(DC_BRUSH));
}
static void oval(Ink g,Color c,double x,double y,double w,double h){
    int a=px(g,x),b=px(g,x+w);paint(g,c);Ellipse(g.dc,a<b?a:b,py(g,y),a<b?b:a,py(g,y+h));
}
static void line(Ink g,Color c,double x,double y,double u,double v){
    SelectObject(g.dc,GetStockObject(DC_PEN));SetDCPenColor(g.dc,rgb(c));
    MoveToEx(g.dc,px(g,x),py(g,y),NULL);LineTo(g.dc,px(g,u),py(g,v));
}
static void stroke(Ink g,Color c,double x,double y,double u,double v,double w){
    double dx=u-x,dy=v-y, len=sqrt(dx*dx+dy*dy);
    if(len<0.01)return;
    dx*=w/(2*len);dy*=w/(2*len);
    POINT p[4]={{px(g,x-dy),py(g,y+dx)},{px(g,u-dy),py(g,v+dx)},
                {px(g,u+dy),py(g,v-dx)},{px(g,x+dy),py(g,y-dx)}};
    paint(g,c);Polygon(g.dc,p,4);
}
static Ink place(Ink g,double x,double y,double scale){
    Ink local={g.dc,px(g,x),py(g,y),g.s*scale,g.mirror};return local;
}
static Color mix(Color a,Color b,double t){
    int r=(int)(((a>>16)&255)*(1-t)+((b>>16)&255)*t);
    int g=(int)(((a>>8)&255)*(1-t)+((b>>8)&255)*t);
    int v=(int)((a&255)*(1-t)+(b&255)*t);return (r<<16)|(g<<8)|v;
}
static void grad(Ink g,int y,int end,Color a,Color b){
    for(int i=y;i<end;i+=2)rect(g,mix(a,b,(double)(i-y)/(end-y)),0,i,960,2);
}
static unsigned grain(unsigned i){i^=i>>16;i*=0x7feb352dU;i^=i>>15;i*=0x846ca68bU;return i^(i>>16);}

static void bell(Ink g){
    /* Crown, paired dragon loops, the cast body's shoulder, rim and clapper. */
    oval(g,0x503e34,-18,-100,36,31);oval(g,0xd39d55,-15,-99,30,28);
    oval(g,0x192d32,-9,-95,18,17);
    SHAPE(g,0x233437,-34,-71,-21,-81,20,-81,34,-71,40,-44,45,-7,64,10,61,22,38,29,-35,29,-61,22,-65,12,-47,-5,-39,-57);
    SHAPE(g,0xad7746,-33,-70,-18,-78,17,-78,31,-69,37,-46,43,-7,56,9,42,15,-46,14,-58,10,-44,-5,-38,-53);
    SHAPE(g,0xd6aa66,-30,-68,-15,-75,1,-76,-13,-65,-23,-26,-30,-6,-40,6,-52,8,-41,-8);
    SHAPE(g,0x72634a,12,-75,29,-67,34,-44,39,-8,49,7,11,11,20,-17,18,-53);
    SHAPE(g,0x43534b,26,-62,32,-45,37,-7,48,7,30,9,31,-9);
    for(int i=0;i<3;i++){
        int y=-64+6*i;stroke(g,0x6e5a42,-32-i,y,0,y+4,2);stroke(g,0xefc47c,0,y+4,31+i,y,1);
    }
    for(int j=0;j<3;j++)for(int i=0;i<8;i++){
        int x=-27+i*8,y=-42+j*7-(x*x)/250;
        oval(g,0x716044,x-2,y,5,5);oval(g,0xefc882,x-2,y,3,2);
    }
    SHAPE(g,0x7d6346,0,-21,11,-10,0,2,-12,-9);
    SHAPE(g,0xeac381,0,-17,7,-10,0,-2,-7,-9);
    SHAPE(g,0x574b3e,0,-13,3,-10,0,-7,-3,-10);
    oval(g,0xf2cb87,-64,7,128,21);oval(g,0x76583c,-61,11,122,18);
    oval(g,0x302f30,-53,15,106,12);oval(g,0x906d49,-8,15,16,17);
    stroke(g,0x594f3f,1,31,2,47,3);
    SHAPE(g,0xba7650,2,46,6,54,3,68,1,58,-3,66,-4,56);
}
static void roof(Ink g,int x,int y,int w,int h,Color face,Color top){
    rect(g,face,x,y,w,h);
    SHAPE(g,top,x-5,y+1,x+6,y-4,x+w/3,y-13,x+w*2/3,y-12,x+w-5,y-4,x+w+6,y-2,x+w+2,y+3,x+2,y+4);
    line(g,mix(face,0xc19872,.32),x,y+4,x+w,y+2);
    for(int i=5;i<w-3;i+=7)if(grain(x+i)%3)rect(g,0xc58e62,x+i,y+8,2,4);
}
static void landscape(Ink g,int scene){
    int dawn=scene==5;
    int horizon=scene==0||dawn?341:scene>=3?207:185;
    Color skyTop=dawn?0x465068:0x152d41,skyMid=dawn?0xd49b76:0x6b8b8a;
    grad(g,0,horizon,skyTop,skyMid);
    int mx=scene==0?727:scene==2||scene==4?281:685;
    int my=scene==0?149:dawn?191:92, radius=scene==0?101:dawn?55:34;
    for(int i=7;i>=1;i--)oval(g,mix(skyMid,0xedbc84,.04*(8-i)),mx-radius-i*4,my-radius-i*4,2*radius+8*i,2*radius+8*i);
    oval(g,dawn?0xffdb9d:0xeacb8e,mx-radius,my-radius,2*radius,2*radius);
    for(int i=0;i<125;i++){
        unsigned z=grain(i+774);
        int x=z%960,y=(z>>11)%(unsigned)horizon;
        int len=(z>>21)%75+4;
        if((x-mx)*(x-mx)+(y-my)*(y-my)<radius*radius)continue;
        line(g,mix(skyTop,skyMid,(.25+.65*y/horizon)),x,y,x+len,y);
    }
    /* Three ridgelines with broken contour hatching. */
    for(int layer=0;layer<3;layer++){
        int xy[112],n=44;
        Color ridge=mix(dawn?0x968782:0x63818a,0x233d4a,layer*.34);
        for(int j=0;j<n;j++){
            int x=j*23-12;
            int y=horizon-64+layer*17+(int)(sin(x*.011+2*layer)*18+cos(x*.022+layer)*11)+(int)(grain(j+layer*99)%13);
            xy[2*j]=x;xy[2*j+1]=y;
        }
        xy[2*n]=978;xy[2*n+1]=horizon+12;xy[2*n+2]=-12;xy[2*n+3]=horizon+12;
        shape(g,ridge,xy,n+2);
        for(int j=1;j<n-1;j+=2){
            int x=xy[2*j],y=xy[2*j+1];
            line(g,mix(ridge,skyMid,.26),x,y+2,x-19,y+17);
        }
    }
    for(int i=-1;i<43;i++){
        unsigned r=grain(i+57);int x=i*24,y=horizon-10-(int)(r%18);
        roof(g,x,y,20+r%17,36,0x304952,0x283f4c);
        if(i%7==0){
            rect(g,0x30454c,x+9,y-28,7,32);roof(g,x+2,y-26,21,7,0x354d54,0x263e49);
            line(g,0x304951,x+13,y-30,x+13,y-48);
        }
    }
    grad(g,horizon,540,dawn?0x7b9494:0x426f76,dawn?0x314f5d:0x183945);
    for(int i=0;i<1000;i++){
        unsigned r=grain(i+333);int x=r%960,y=horizon+((r>>11)%(540-horizon));
        Color c=(abs(x-mx)<(y-horizon)/3+29&&i%3==0)?0xd2aa77:mix(0x345664,0x6b9290,(r%20)*.043);
        rect(g,c,x,y,3+((r>>23)%35),1+(y>460&&i%5==0));
    }
}
static void chain(Ink g,int x,int y,int u,int v,int sag){
    int lx=x,ly=y;
    for(int i=1;i<=12;i++){
        double t=i/12.;int nx=x+(int)((u-x)*t),ny=y+(int)((v-y)*t+4*sag*t*(1-t));
        stroke(g,0x24383c,lx,ly,nx,ny,3);
        line(g,0x8b8066,lx,ly-1,nx,ny-1);lx=nx;ly=ny;
    }
}
static void tower(Ink g){
    /* Timber belfry, built around the opening so the moon shows through. */
    SHAPE(g,0x152b33,-130,95,-110,85,-87,-118,-70,-118,-83,86,77,86,68,-121,84,-120,105,85,126,94,127,104,-133,104);
    SHAPE(g,0x855c41,-103,84,-86,-115,-79,-115,-94,82);
    SHAPE(g,0x8d6543,90,84,77,-116,82,-116,99,84);
    stroke(g,0x27383a,-94,-100,-62,-72,11);stroke(g,0x27383a,91,-102,60,-73,11);
    SHAPE(g,0x192e35,-147,-105,-125,-110,-92,-125,-48,-153,-15,-163,12,-166,42,-154,80,-132,119,-116,150,-111,138,-101,105,-98,-101,-93,-132,-98);
    SHAPE(g,0x627372,-145,-106,-110,-116,-75,-137,-55,-147,-27,-158,3,-163,-10,-154,-66,-128,-108,-110);
    SHAPE(g,0xbc9567,-137,-101,-82,-108,3,-115,75,-111,139,-107,122,-102,-91,-99);
    for(int i=0;i<12;i++){
        int x=-110+i*19;
        int y=-158+abs(x)*4/11;
        line(g,0x465657,x*0.67,y,x,-108+abs(x)/36);
        if(i%2==0)line(g,0x60706a,x*0.67+2,y+3,x+2,-110+abs(x)/36);
    }
    SHAPE(g,0x8b7356,-24,-160,-9,-169,8,-171,24,-161,7,-165,-9,-165);
    stroke(g,0x2d3e41,-4,-168,-4,-183,3);oval(g,0x89907a,-7,-180,7,5);
    rect(g,0x553e32,-95,-99,191,10);rect(g,0xb28b5e,-91,-99,181,2);
    for(int i=-80;i<=85;i+=13)rect(g,0xa67e52,i,-97,3,6);
    stroke(g,0x372e2b,0,-100,0,-77,6);
    bell(place(g,0,-5,.79));
    for(int i=-82;i<=82;i+=21)rect(g,0x263b3c,i,59,4,29);
    rect(g,0x8a7153,-98,58,196,4);rect(g,0x253a3e,-102,62,204,5);
    for(int i=0;i<5;i++)rect(g,i%2?0x63594a:0x364446,-132-i*5,101+i*4,264+i*10,5);
}
static void boat(Ink g){
    SHAPE(g,0x182e37,-79,-13,-57,-6,39,-5,79,-21,65,-3,42,8,-41,10,-64,4);
    SHAPE(g,0xb88554,-80,-14,-56,-9,36,-8,78,-22,68,-15,39,-4,-57,-5);
    SHAPE(g,0x4b5148,-64,-3,39,1,57,-4,38,6,-41,7);
    rect(g,0x382f30,-38,-34,4,29);rect(g,0x382f30,26,-35,4,29);
    SHAPE(g,0x273e42,-54,-30,-34,-45,11,-47,42,-34,40,-30,-21,-34);
    line(g,0xb49569,-53,-31,-30,-43);
    for(int i=-32;i<27;i+=14){oval(g,0xdb975f,i,-29,8,10);rect(g,0xf8dc9f,i+2,-28,3,6);}
    SHAPE(g,0x283d43,41,-6,43,-18,48,-22,53,-19,55,-7);
    oval(g,0x9d8264,45,-29,8,10);
    SHAPE(g,0x37484a,40,-25,48,-31,57,-26,52,-24);
    stroke(g,0x786a51,45,-47,72,11,2);
}
static void floodwall(Ink g,int battle){
    int y=battle?171:149;
    for(int i=0;i<4;i++){
        Ink loc=place(g,494+103*i,y,1);
        SHAPE(loc,0x344a50,-45,45,-43,-18,-35,-32,-24,-32,-18,-21,31,-21,36,-36,45,-36,52,-21,52,49);
        rect(loc,0x162f39,-19,-13,48,58);rect(loc,0x79918a,-41,-18,6,67);
        for(int j=0;j<8;j++)rect(loc,j%2?0x476367:0x425b5d,-18,-12+j*6,44,4);
        for(int j=0;j<5;j++)rect(loc,0x75877b,-16+j*9,0,2,44);
        roof(loc,-44,-30,91,9,0x6d6858,0x273c43);
    }
    tower(place(g,768,battle?124:112,.62));
}
static void embankment(Ink g,int battle,int gate){
    int y=battle?239:259;
    SHAPE(g,0x273f45,0,y+12,960,y-17,960,540,0,540);
    SHAPE(g,gate?0x526164:0x64695f,0,y+18,960,y-12,960,499,0,524);
    for(int row=0;row<9;row++){
        int top=y+20+row*27;
        for(int j=-1;j<20;j++){
            unsigned r=grain((row+4)*91+j);int x=j*59+(row%2)*27;
            int l=top-x/32+(int)(r%4);
            Color base=gate?0x46575b:0x595e56;
            Color c=mix(base,0xb09b79,(r%21)*.012);
            SHAPE(g,c,x+2,l+2,x+51,l,x+57,l+5,x+52,l+21,x+4,l+24,x-3,l+18);
            line(g,mix(c,0xb9b192,.22),x+2,l+2,x+47,l);
            if(r%4==0)line(g,0x425356,x+6,l+18,x+28,l+16);
        }
    }
    for(int i=-1;i<24;i++){
        int x=i*44,y0=y-x/32;
        SHAPE(g,0x293c40,x,y0,x+41,y0-2,x+43,y0+10,x+1,y0+13);
        SHAPE(g,0x9a9a81,x-2,y0-3,x+38,y0-5,x+42,y0-2,x,y0+1);
    }
    for(int i=-1;i<10;i++){
        int x=i*116+8,y0=y-x/32;
        chain(g,x,y0-14,x+116,y0-18,11);
        SHAPE(g,0x2c4043,x-4,y0,x-4,y0-19,x,y0-23,x+5,y0-20,x+5,y0+1);
        rect(g,0xc4a16b,x-4,y0-17,9,3);
    }
    SHAPE(g,0x263b41,0,497,960,468,960,540,0,540);
    for(int j=0;j<3;j++)line(g,0x6b7164,0,497+7*j,960,468+7*j);
    for(int i=0;i<28;i++){
        int x=i*37,y0=496-x/32;line(g,0x162f39,x,y0+2,x-5,y0+10);
    }
}
static void willow(Ink g){
    /* Sweeping bank-side willow in the near plane, kept outside the path. */
    for(int i=0;i<20;i++){
        int x=i*7-24,y=(int)(sin(i*.23)*13)-7,tip=y+12+(int)(grain(i+37)%34);
        line(g,0x324d4c,x+9,y,x,tip);
        for(int j=y+4;j<tip;j+=6){
            SHAPE(g,0x425c56,x+(tip-j)/6,j,x-4+(tip-j)/6,j+2,x-6+(tip-j)/6,j+8);
            SHAPE(g,0x4c685d,x+(tip-j)/6,j+2,x+6+(tip-j)/6,j+6,x+4+(tip-j)/6,j+9);
        }
    }
    SHAPE(g,0x253f43,-10,-15,159,-12,119,-4,78,1,52,18,24,28,-10,24);
    SHAPE(g,0x50665a,22,20,45,13,73,-1,60,6,47,16);
}
static void signalPost(Ink g,int gate){
    SHAPE(g,0x2c4248,-9,1,-8,-8,8,-9,12,-5,12,2);
    rect(g,0x3e4949,-3,-55,6,50);rect(g,0xb59362,-2,-52,1,44);
    stroke(g,0x4a4b42,-7,-54,20,-55,3);
    SHAPE(g,gate?0x954a40:0xc3ab79,6,-53,19,-53,19,-25,14,-30,10,-25,6,-29);
    SHAPE(g,gate?0xea9b65:0xe8d09c,12,-47,16,-43,12,-39,8,-43);
    line(g,0xd7aa70,-5,-10,6,-11);
}
static void buildScene(Ink g,int scene){
    landscape(g,scene);
    if(scene==0||scene==5){
        if(scene==0){
            SHAPE(g,0x20383e,527,497,598,449,656,428,762,420,837,390,940,363,960,359,960,540,385,540);
            SHAPE(g,0x263d42,584,416,945,416,936,448,908,456,853,452,811,467,752,457,704,478,631,458,594,443);
            for(int i=0;i<13;i++){
                int x=595+i*28;
                SHAPE(g,i%3?0x3b4b48:0x47534e,x,418,x+24,418,x+20,430,x+1,433,x-3,428);
            }
            tower(place(g,766,283,1.15));
            boat(place(g,505,425,.47));
            /* Dark bank at left gives the hand-lettered title a quiet field. */
            SHAPE(g,0x203847,0,0,108,0,67,36,95,50,70,52,34,48,0,91);
            SHAPE(g,0x1c3440,0,472,105,452,177,457,275,480,337,468,429,488,501,506,561,540,0,540);
            for(int i=0;i<52;i++){int x=grain(i+9)%960;int y=516+(int)(grain(i+41)%24);
                line(g,0x244447,x,y,x-6,y-20-(grain(i)%26));}
        }else{tower(place(g,850,304,.43));boat(place(g,689,416,1.32));}
    }else{
        if(scene==2||scene==4)floodwall(g,scene==4);
        else {tower(place(g,812,scene==3?180:155,.36));boat(place(g,290,scene==3?222:210,.31));}
        embankment(g,scene>=3,scene==2||scene==4);
        if(scene==1){
            willow(place(g,0,0,1.1));
            signalPost(place(g,847,231,1),0);
            /* Boat landing below the promenade and its mooring ropes. */
            for(int i=0;i<7;i++){
                int x=54+i*11;
                SHAPE(g,0x736d59,x,495,x+9,494,x+24,533,x+14,534);
                line(g,0x958366,x+1,497,x+13,529);
            }
            stroke(g,0x493f38,54,495,63,529,5);
            chain(g,132,482,174,480,7);
        }else if(scene==2){
            signalPost(place(g,604,237,.95),1);
            signalPost(place(g,890,228,1),1);
            for(int i=0;i<4;i++){
                int x=171+i*222,y=498-x/32;
                oval(g,0x182f35,x,y,24,10);
                oval(g,0x977b52,x+4,y+2,16,6);
                oval(g,0x263e43,x+7,y+3,10,3);
            }
        }
    }
}
static HDC cached[6];
static int cacheScene(int scene){
    HDC memory=CreateCompatibleDC(canvas);
    if(!memory)return 0;
    HBITMAP bitmap=CreateCompatibleBitmap(canvas,960,540);
    if(!bitmap){DeleteDC(memory);return 0;}
    SelectObject(memory,bitmap);
    buildScene((Ink){memory,0,0,1,0},scene);
    cached[scene]=memory;return 1;
}
void art_backdrop(int scene,int frame){
    if(scene<0||scene>5)scene=0;
    Ink g={canvas,0,0,1,0};
    int restore=SaveDC(canvas);
    if(cached[scene]||cacheScene(scene))BitBlt(canvas,0,0,960,540,cached[scene],0,0,SRCCOPY);
    else buildScene(g,scene);
    int river=scene==0||scene==5?342:scene>=3?208:186;
    for(int i=0;i<43;i++){
        unsigned r=grain(i+901);int phase=(frame/3+i*31)%120;
        int x=(r%960+phase/3)%960,y=river+1+(int)((r>>8)%(scene==0||scene==5?83:31));
        if(phase<88)line(g,mix(0x547b7e,0xa9b697,sin(phase*3.14159/88)),x,y,x+2+phase/9,y);
    }
    for(int i=0;i<17;i++){
        unsigned r=grain(i+123);int x=(int)(r%960)+((frame/5+i*7)%27),y=20+(int)((r>>11)%388)-(frame/4+i*13)%34;
        if((frame/12+i)%7<4)rect(g,i%3?0xc7a973:0xe7ce8e,x,y,i%5==0?3:2,2);
    }
    RestoreDC(canvas,restore);
}
#include "pixelcast.h"

/* A premultiplied navy-black ellipse allows the stone's own hue and lighting
   to show through.  Pixels just under the boots get a tight contact core. */
static void contactShadow(int x,int y,int rx,int ry){
    enum { W=96,H=24 };
    static HDC shadow;
    if(!shadow){
        BITMAPINFO spec={0};
        spec.bmiHeader.biSize=sizeof(BITMAPINFOHEADER);
        spec.bmiHeader.biWidth=W;spec.bmiHeader.biHeight=-H;
        spec.bmiHeader.biPlanes=1;spec.bmiHeader.biBitCount=32;
        uint32_t *pixels=NULL;
        HBITMAP bitmap=CreateDIBSection(canvas,&spec,DIB_RGB_COLORS,(void**)&pixels,NULL,0);
        if(!bitmap)return;
        shadow=CreateCompatibleDC(canvas);
        if(!shadow){DeleteObject(bitmap);return;}
        SelectObject(shadow,bitmap);
        for(int iy=0;iy<H;iy++)for(int ix=0;ix<W;ix++){
            double dx=(ix+.5-W*.5)/(W*.5),dy=(iy+.5-H*.5)/(H*.5);
            double falloff=fmax(0,1-dx*dx-dy*dy);
            unsigned a=(unsigned)(145*falloff*falloff+23*pow(falloff,7));
            pixels[iy*W+ix]=(a<<24)|((a*11/255)<<16)|((a*16/255)<<8)|(a*28/255);
        }
    }
    BLENDFUNCTION blend={AC_SRC_OVER,0,255,AC_SRC_ALPHA};
    AlphaBlend(canvas,x-rx,y-ry,rx*2,ry*2,shadow,0,0,W,H,blend);
}
extern int art_chibi(int who,int x,int y,int scale,int pose,int frame);
extern int art_chibi_alpha(int who,int x,int y,int scale,int pose,int frame,int alpha);
void art_actor(int id,int xFeet,int yFeet,int scalePercent,int pose,int frame){
    if(!scalePercent)return;
    int restore=SaveDC(canvas);
    double size=fabs(scalePercent*.01);
    int width=(id==10||id==11||id==12)?44:(id>=8&&id<=13)?28:18;
    contactShadow(xFeet,yFeet,(int)lround((width+5)*size),(int)lround(((id==10||id==11||id==12)?9:6)*size));
    if((id>=8 && id<=13) || !art_chibi(id,xFeet,yFeet,scalePercent,pose,frame))
        pixelActor(id,xFeet,yFeet,scalePercent,pose,frame);
    RestoreDC(canvas,restore);
}
void art_actor_alpha(int id,int xFeet,int yFeet,int scalePercent,int pose,int frame,int alpha){
    if(!scalePercent || alpha<=0)return;
    int restore=SaveDC(canvas);
    if((id>=0 && id<8) || (id>=14 && id<=21)) art_chibi_alpha(id,xFeet,yFeet,scalePercent,pose,frame,alpha);
    RestoreDC(canvas,restore);
}
/* Rich visual effects for Romancing SaGa battle & expressive field footsteps.
   kind: 1=SlashArc, 2=Shockwave, 3=WaterLightPillar, 4=SpearBeam,
         5=HiramekiLightbulb, 6=FootRipple, 7=GuardShield, 8=RenkeiFlash */
void art_vfx(int kind,int x,int y,int color,int size,int frame){
    int restore=SaveDC(canvas);
    Ink g={canvas,x,y,1,0};
    if(kind==1){ /* Sweeping Crescent Slash Arc */
        double p = frame / 14.0;
        if(p<0) p=0; if(p>1) p=1;
        int r = size>0 ? size : 58;
        for(int i=0;i<10;i++){
            double a0 = -2.2 + i*0.24 + p*1.1;
            double a1 = a0 + 0.28;
            double rad = r * (0.7 + 0.35*p);
            double x0 = cos(a0)*rad, y0 = sin(a0)*rad*0.75;
            double x1 = cos(a1)*rad, y1 = sin(a1)*rad*0.75;
            double th = (1.0 - p*0.7) * (6.5 - fabs(i-4.5)*0.9);
            if(th>0.8){
                stroke(g,color,x0,y0,x1,y1,th+2.5);
                stroke(g,0xfff8e0,x0,y0,x1,y1,th*0.6);
            }
        }
        for(int i=0;i<6;i++){
            double ang = -1.5 + i*0.55 + p*0.4;
            double dist = r*(0.5 + p*0.85);
            rect(g,0xffe89a,cos(ang)*dist,sin(ang)*dist*0.75,4,3);
        }
    } else if(kind==2){ /* Hammer / Heavy Impact Shockwave Rings + Sparks */
        double p = frame / 18.0; if(p>1) p=1;
        int r = (int)((size>0?size:65) * (0.25 + p*1.1));
        SelectObject(canvas,GetStockObject(NULL_BRUSH));
        HPEN pen1 = CreatePen(PS_SOLID, max(1, (int)(5*(1-p))), rgb(color));
        HPEN pen2 = CreatePen(PS_SOLID, max(1, (int)(3*(1-p))), rgb(0xfff4cf));
        HGDIOBJ old = SelectObject(canvas,pen1);
        Ellipse(canvas,x-r,y-r/2,x+r,y+r/2);
        SelectObject(canvas,pen2);
        Ellipse(canvas,x-r*3/4,y-r*3/8,x+r*3/4,y+r*3/8);
        SelectObject(canvas,old);
        DeleteObject(pen1); DeleteObject(pen2);
        for(int i=0;i<10;i++){
            double a = i*0.6283 + p*0.5;
            double d = r*(0.4 + p*0.85);
            rect(g,i%2?0xffdf85:color,cos(a)*d,sin(a)*d*0.55 - p*18,4,3);
        }
    } else if(kind==3){ /* Water / Lantern Light Pillar (Suzu Magic & Heal) */
        double p = frame / 22.0; if(p>1) p=1;
        int w = (int)((size>0?size:44) * sin(p*3.14159));
        if(w>2){
            rect(g,color,-w/2,-150,w,160);
            rect(g,0xfff6d8,-w/4,-150,w/2,160);
        }
        for(int i=0;i<12;i++){
            double ang = frame*0.18 + i*0.52;
            double rx = cos(ang) * (18 + (size>0?size/2:22));
            double ry = -10 - ((frame*5 + i*19) % 135);
            rect(g,i%2?0xfff6c8:color,rx,ry,4,4);
        }
    } else if(kind==4){ /* Piercing Spear Thrust Beam (Genji) */
        double p = frame / 14.0; if(p>1) p=1;
        int len = (int)((size>0?size:130) * (0.4 + p*0.8));
        int th = max(1, (int)(10*(1-p*0.75)));
        stroke(g,color,-len/2,0,len/2,0,th+4);
        stroke(g,0xfff9e2,-len/2,0,len/2,0,th);
        for(int i=0;i<3;i++){
            int rx = -len/4 + i*(len/4);
            int rr = 14 + i*6 + (int)(p*14);
            SelectObject(canvas,GetStockObject(NULL_BRUSH));
            HPEN pen = CreatePen(PS_SOLID,2,rgb(0xfff0b0));
            HGDIOBJ old = SelectObject(canvas,pen);
            Ellipse(canvas,x+rx-6,y-rr,x+rx+6,y+rr);
            SelectObject(canvas,old); DeleteObject(pen);
        }
    } else if(kind==5){ /* Iconic Romancing SaGa Hirameki Lightbulb (ピコーン！) */
        double pop = frame < 6 ? (frame / 6.0) : 1.0;
        double s = (0.5 + 0.6*pop) * (size>0 ? size/100.0 : 1.0);
        Ink b = {canvas, x, y - (int)(pop*8), s, 0};
        /* Radiating golden rays */
        for(int i=0;i<8;i++){
            double a = i*0.7854 + (frame*0.03);
            double r0 = 19, r1 = 28 + (frame%6)*2;
            stroke(b,0xffe87a,cos(a)*r0,sin(a)*r0,cos(a)*r1,sin(a)*r1,3);
            stroke(b,0xffffff,cos(a)*r0,sin(a)*r0,cos(a)*(r0+6),sin(a)*(r0+6),1.5);
        }
        /* Outer glow + glass bulb + filament + screw base */
        oval(b,0xffcf48,-17,-17,34,34);
        oval(b,0xfff39e,-13,-13,26,26);
        oval(b,0xffffff,-8,-10,14,14);
        rect(b,0x8a6d3b,-6,13,12,7);
        rect(b,0x4a3a24,-4,20,8,3);
        stroke(b,0xff9d2e,-3,6,0,-4,2);
        stroke(b,0xff9d2e,3,6,0,-4,2);
    } else if(kind==6){ /* Wet Cobblestone Footstep Water Ripple */
        double p = (frame % 16) / 16.0;
        int rx = 6 + (int)(p * (size>0?size:18));
        int ry = 2 + (int)(p * 6);
        SelectObject(canvas,GetStockObject(NULL_BRUSH));
        HPEN pen = CreatePen(PS_SOLID,1,rgb(p<0.5?0xa8e6dc:0x5b8f94));
        HGDIOBJ old = SelectObject(canvas,pen);
        Ellipse(canvas,x-rx,y-ry,x+rx,y+ry);
        SelectObject(canvas,old); DeleteObject(pen);
    } else if(kind==7){ /* Guard / Barrier Shimmer Arc */
        SelectObject(canvas,GetStockObject(NULL_BRUSH));
        HPEN pen = CreatePen(PS_SOLID,2,rgb(color?color:0x7de8d5));
        HGDIOBJ old = SelectObject(canvas,pen);
        int pulse = (int)(sin(frame*0.25)*3);
        Arc(canvas,x-26-pulse,y-76,x+34+pulse,y+6,x+18,y-76,x+18,y+6);
        SelectObject(canvas,old); DeleteObject(pen);
    } else if(kind==8){ /* Renkei Combo Chain Diagonal Speed-Lines */
        for(int i=0;i<7;i++){
            int sx = ((frame*28 + i*145) % 1100) - 100;
            int sy = 75 + i*38;
            stroke(g,i%2?0xffd369:0x8be9dc,sx-x,sy-y,sx+160-x,sy-36-y,i%2?3:2);
        }
    } else if(kind==9){ /* Multi-Flurry Cross Slashes + Petals/Embers (紅蓮連斬 / 灰潮月花) */
        double p = frame / 18.0; if(p>1) p=1;
        int r = size>0 ? size : 70;
        for(int k=0;k<4;k++){
            double a = (k*0.785) + p*0.6;
            double c = cos(a)*r, s = sin(a)*r*0.75;
            double th = (1.0 - p*0.65) * 6.0;
            if(th>0.8){
                stroke(g,color,-c,-s,c,s,th+2);
                stroke(g,0xfff8e8,-c*0.8,-s*0.8,c*0.8,s*0.8,th*0.5);
            }
        }
        for(int i=0;i<14;i++){
            double ang = i*0.45 + p*1.4;
            double dist = r*(0.3 + p*1.1);
            rect(g,i%3==0?0xffd6e0:i%2?0xffe89a:color,cos(ang)*dist,sin(ang)*dist*0.7 - p*14,5,4);
        }
    } else if(kind==10){ /* Full-Width Horizontal Iaido Dawn Flash (夜明け一文字) */
        double p = frame / 18.0; if(p>1) p=1;
        int w = (int)((size>0?size:220) * (0.5 + p*1.2));
        int th = max(1, (int)(16*(1-p*0.85)));
        stroke(g,color,-w,0,w,0,th+6);
        stroke(g,0xffffff,-w,0,w,0,th);
        for(int i=0;i<12;i++){
            double a = i*0.5236;
            double d = 24 + p*95;
            rect(g,i%2?0xfff6c0:color,cos(a)*d,sin(a)*d*0.45,6,3);
        }
    } else if(kind==11){ /* Spinning Thrown Hand-Axe Projectile (トマホーク) */
        double ang = frame * 0.55;
        double c = cos(ang), s = sin(ang);
        stroke(g,0x9c6c44,-14*c,-14*s,14*c,14*s,4);
        stroke(g,0xe6f0f5,6*c-8*s,6*s+8*c,14*c+6*s,14*s-6*c,7);
        stroke(g,color,4*c-6*s,4*s+6*c,12*c+5*s,12*s-5*c,3);
    } else if(kind==12){ /* High Nabla Cyclone Slash Flurry (高速ナブラ) */
        double p = frame / 18.0; if(p>1) p=1;
        int r = size>0 ? size : 76;
        for(int i=0;i<6;i++){
            double a0 = i*1.047 + frame*0.42;
            double a1 = a0 + 0.9;
            stroke(g,i%2?color:0x7ce6f0,cos(a0)*r,sin(a0)*r*0.65,cos(a1)*r,sin(a1)*r*0.65,5*(1-p*0.6));
            stroke(g,0xffffff,cos(a0)*r*0.7,sin(a0)*r*0.45,cos(a1)*r*0.7,sin(a1)*r*0.45,2.5*(1-p*0.6));
        }
        oval(g,color,-10,-10,20,20);
        oval(g,0xffffff,-5,-5,10,10);
    } else if(kind==13){ /* Final Letter Pinpoint Star Pierce (ファイナルレター) */
        double p = frame / 18.0; if(p>1) p=1;
        int r = (int)((size>0?size:90) * (0.3 + p*1.1));
        int th = max(1, (int)(9*(1-p*0.75)));
        stroke(g,color,-r,0,r,0,th+2);
        stroke(g,color,0,-r*0.7,0,r*0.7,th+2);
        stroke(g,0xffffff,-r*0.85,0,r*0.85,0,th*0.6);
        stroke(g,0xffffff,0,-r*0.6,0,r*0.6,th*0.6);
        for(int i=0;i<8;i++){
            double a = i*0.7854 + 0.39;
            double d = r*0.65;
            stroke(g,0xffe89a,0,0,cos(a)*d,sin(a)*d*0.7,2);
        }
    } else if(kind==14){ /* Maelstrom Swirling Whirlpool Vortex (激流の渦) */
        double p = frame / 20.0; if(p>1) p=1;
        int r = size>0 ? size : 86;
        for(int ring=0;ring<4;ring++){
            double rr = r * (0.3 + ring*0.22) * (0.7 + 0.4*p);
            for(int s=0;s<8;s++){
                double a0 = s*0.785 + frame*0.25 + ring*0.5;
                double a1 = a0 + 0.55;
                stroke(g,ring%2?0xa6f6ff:color,cos(a0)*rr,sin(a0)*rr*0.45,cos(a1)*rr,sin(a1)*rr*0.45,4);
            }
        }
    } else if(kind==15){ /* Ground Tremor & Bronze Pillar Eruption (震水打 / 杭砕き / 鐘楼砕き) */
        double p = frame / 18.0; if(p>1) p=1;
        int h = (int)((size>0?size:110) * sin(p*3.14159));
        if(h>4){
            SHAPE(g,color,-22,30,-8,30-h,8,30-h,22,30);
            SHAPE(g,0xfff3c0,-10,30,-3,30-h*4/5,3,30-h*4/5,10,30);
        }
        for(int i=0;i<8;i++){
            int rx = -40 + i*11 + (int)(sin(frame+i)*4);
            int ry = 24 - (int)(p*65) - (i%3)*12;
            rect(g,i%2?0xffe082:color,rx,ry,5,5);
        }
    } else if(kind==16){ /* Dragon Lightning Spear Bolt (龍尾貫き) */
        double p = frame / 18.0; if(p>1) p=1;
        int len = size>0 ? size : 190;
        int prevX = -len/2, prevY = 0;
        for(int i=1;i<=8;i++){
            int nx = -len/2 + (len*i)/8;
            int ny = (i==8) ? 0 : (((i%2)?1:-1) * (14 + ((frame*7 + i*13) % 14)));
            stroke(g,color,prevX,prevY,nx,ny,7*(1-p*0.5));
            stroke(g,0xffffff,prevX,prevY,nx,ny,3*(1-p*0.5));
            prevX = nx; prevY = ny;
        }
    } else if(kind==17){ /* Golden Arrow Streak / Star-Rain Barrage (レイラ弓技) */
        double p = frame / 16.0; if(p>1) p=1;
        int cnt = size > 70 ? 6 : 2;
        for(int i=0;i<cnt;i++){
            int ox = -70 + (int)(p * 140) - i*18;
            int oy = (cnt>2 ? -55 + i*18 : 0) + (int)(p * (cnt>2 ? 32 : 0));
            stroke(g,color,ox-26,oy-(cnt>2?10:0),ox+16,oy,4);
            stroke(g,0xffffff,ox-18,oy-(cnt>2?7:0),ox+18,oy,2);
            rect(g,0xffe89a,ox+14,oy-2,5,5);
        }
    } else if(kind==18){ /* Solar Flare / Sunburst (太陽の術) */
        double p = frame / 20.0; if(p>1) p=1;
        int r = (int)((size>0?size:68) * sin(p*3.14159));
        if(r>4){
            oval(g,color,-r,-r,r*2,r*2);
            oval(g,0xffe885,-r*2/3,-r*2/3,r*4/3,r*4/3);
            oval(g,0xffffff,-r/3,-r/3,r*2/3,r*2/3);
            for(int i=0;i<12;i++){
                double a = i*0.5236 + frame*0.08;
                stroke(g,0xffd86b,cos(a)*r*0.8,sin(a)*r*0.8,cos(a)*r*1.5,sin(a)*r*1.5,3);
            }
        }
    }
    RestoreDC(canvas,restore);
}
/* Crisp pixel-art Romancing SaGa weapon/art icons (32x32 centered at x,y).
   kind: 0=Blade, 1=Dagger, 2=Martial, 3=Club/Hammer, 4=Axe, 5=Shield,
         6=Staff, 7=Water, 8=Lantern/Light, 9=Spear, 10=Greatsword */
void art_weapon_icon(int kind,int x,int y,int selected){
    int restore=SaveDC(canvas);
    Ink g={canvas,x,y,1,0};
    /* Classic RS2/RS3 beveled icon tile */
    Color border = selected ? 0xffd86b : 0x7d98a8;
    Color bgTop  = selected ? 0x2c4b68 : 0x162738;
    Color bgBot  = selected ? 0x1a3147 : 0x0e1924;
    rect(g,border,-17,-17,34,34);
    rect(g,bgTop,-15,-15,30,15);
    rect(g,bgBot,-15,0,30,15);
    switch(kind){
    case 0: /* Sword (剣) */
        stroke(g,0xdce8f0,-9,9,10,-10,3);
        stroke(g,0xffffff,-7,7,9,-9,1);
        stroke(g,0xf4c06c,-8,3,-2,9,3);
        stroke(g,0x8b5a3c,-11,11,-6,6,3);
        break;
    case 1: /* Dagger / Rapier (小剣) */
        stroke(g,0x9beeff,-8,8,11,-11,2);
        stroke(g,0xffffff,-6,6,10,-10,1);
        oval(g,0xf4c06c,-9,2,7,7);
        stroke(g,0x8b5a3c,-11,11,-7,7,2);
        break;
    case 2: /* Martial Arts Fist (体術) */
        oval(g,0xf2b38a,-8,-7,16,14);
        rect(g,0xc97b5d,-7,-6,14,3);
        rect(g,0xfff0d4,-6,-2,4,4);
        rect(g,0xe89972,-5,5,10,5);
        break;
    case 3: /* Bronze Bell-Hammer (槌) */
        stroke(g,0x9c6c44,-10,10,5,-5,3);
        SHAPE(g,0x4a3b2c,-1,-11,11,-1,5,5,-7,-5);
        SHAPE(g,0xf4c06c,0,-9,9,-1,4,4,-5,-4);
        rect(g,0xfff3c4,2,-6,3,3);
        break;
    case 4: /* Hand Axe (斧) */
        stroke(g,0x9c6c44,-10,10,7,-7,3);
        SHAPE(g,0xdce4ea,0,-10,11,-8,11,2,4,4,0,-2);
        SHAPE(g,0x90a8b8,2,-8,9,-6,9,0,4,2);
        break;
    case 5: /* Shield (盾) */
        SHAPE(g,0x587a8c,-9,-10,9,-10,9,1,0,11,-9,1);
        SHAPE(g,0x88c8c0,-7,-8,7,-8,7,0,0,8,-7,0);
        rect(g,0xf4c06c,-2,-6,4,11);
        rect(g,0xf4c06c,-6,-2,12,3);
        break;
    case 6: /* Staff (杖) */
        stroke(g,0xc4955a,-10,10,8,-8,3);
        oval(g,0xffe082,3,-12,9,9);
        oval(g,0xffffff,5,-10,4,4);
        break;
    case 7: /* Water Magic (水術) */
        SHAPE(g,0x4ec4e8,0,-12,9,1,6,9,-6,9,-9,1);
        SHAPE(g,0xa6f2ff,0,-7,5,2,3,6,-3,6,-5,2);
        oval(g,0xffffff,-3,-2,3,4);
        break;
    case 8: /* Lantern / Light Magic (灯術) */
        oval(g,0xffca57,-10,-10,20,20);
        oval(g,0xfff2a6,-6,-6,12,12);
        oval(g,0xffffff,-3,-3,6,6);
        stroke(g,0xffe885,0,-14,0,-10,2);
        stroke(g,0xffe885,0,10,0,14,2);
        stroke(g,0xffe885,-14,0,-10,0,2);
        stroke(g,0xffe885,10,0,14,0,2);
        break;
    case 9: /* Harpoon Spear (槍) */
        stroke(g,0x9c6c44,-11,11,5,-5,2.5);
        SHAPE(g,0xdce8f0,2,-6,12,-12,6,-2,3,-3);
        stroke(g,0xffffff,4,-4,11,-11,1);
        break;
    default: /* Greatsword (大剣) */
        stroke(g,0xc8d8e8,-8,8,11,-11,5);
        stroke(g,0xffffff,-6,6,10,-10,2);
        stroke(g,0xd8a858,-9,2,-2,9,4);
        stroke(g,0x5a3e58,-12,12,-6,6,3);
        break;
    }
    RestoreDC(canvas,restore);
}
void art_boat(int x,int y,int scale,int frame){
    int restore=SaveDC(canvas);
    Ink g={canvas,x,y+sin(frame*.08)*2,fabs(scale*.01),scale<0};boat(g);
    RestoreDC(canvas,restore);
}
