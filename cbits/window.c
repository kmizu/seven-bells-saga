#define UNICODE
#define _UNICODE
#include <windows.h>
#include <mmsystem.h>
#include <stdint.h>

HDC canvas;
static HBITMAP pixels;
static HWND window;
static unsigned held, pressed;
static int alive, active;
static HFONT fonts[100];
static HDC alphaDC;
static HBITMAP alphaBmp;
static uint32_t *alphaPix;

static unsigned keymask(WPARAM key) {
    switch(key) {
    case VK_UP: case 'W': return 1;
    case VK_DOWN: case 'S': return 2;
    case VK_LEFT: case 'A': return 4;
    case VK_RIGHT: case 'D': return 8;
    case VK_RETURN: case VK_SPACE: case 'Z': return 16;
    case VK_BACK: case 'X': case VK_ESCAPE: return 32;
    case 'M': return 64;
    case VK_TAB: case 'C': case 'I': return 128;
    case VK_SHIFT: return 256;
    case 'Q': case 'F': return 512;
    case 'T': return 1024;
    default: return 0;
    }
}
static void paint(HDC dc) {
    RECT r;
    GetClientRect(window,&r);
    int w=r.right,h=r.bottom,vw=w,vh=w*540/960;
    if(vh>h){vh=h;vw=h*960/540;}
    SetStretchBltMode(dc,COLORONCOLOR);
    if(canvas && vw>0 && vh>0) StretchBlt(dc,(w-vw)/2,(h-vh)/2,vw,vh,canvas,0,0,960,540,SRCCOPY);
}
static LRESULT CALLBACK proc(HWND hwnd,UINT msg,WPARAM wp,LPARAM lp) {
    switch(msg) {
    case WM_KEYDOWN:
        held |= keymask(wp);
        if(!(lp & (1L<<30))) pressed |= keymask(wp);
        return 0;
    case WM_KEYUP: held &= ~keymask(wp); return 0;
    case WM_KILLFOCUS: held=pressed=0; active=0; return 0;
    case WM_SETFOCUS: active=1; return 0;
    case WM_PRINTCLIENT: if(window) paint((HDC)wp); return 0;
    case WM_PAINT: {
        PAINTSTRUCT ps; HDC dc=BeginPaint(hwnd,&ps);
        FillRect(dc,&ps.rcPaint,(HBRUSH)GetStockObject(BLACK_BRUSH));
        if(window) paint(dc);
        EndPaint(hwnd,&ps); return 0;
    }
    case WM_CLOSE: DestroyWindow(hwnd); return 0;
    case WM_DESTROY: alive=0; PostQuitMessage(0); return 0;
    }
    return DefWindowProcW(hwnd,msg,wp,lp);
}
int game_open(void) {
    SetProcessDPIAware();
    HINSTANCE inst=GetModuleHandleW(NULL);
    WNDCLASSW wc={0}; wc.lpfnWndProc=proc; wc.hInstance=inst;
    wc.hIcon=LoadIconW(inst,MAKEINTRESOURCEW(1));
    wc.hCursor=LoadCursor(NULL,IDC_ARROW); wc.lpszClassName=L"AshbellRPG";
    wc.hbrBackground=(HBRUSH)GetStockObject(BLACK_BRUSH);
    if(!RegisterClassW(&wc)) return 0;
    RECT r={0,0,960,540}; AdjustWindowRect(&r,WS_OVERLAPPEDWINDOW,FALSE);
    window=CreateWindowW(wc.lpszClassName,L"蒼鐘のイストリア  |  ASHEN RING CHRONICLES",WS_OVERLAPPEDWINDOW,
        CW_USEDEFAULT,CW_USEDEFAULT,r.right-r.left,r.bottom-r.top,NULL,NULL,inst,NULL);
    if(!window) return 0;
    HDC screen=GetDC(window); canvas=CreateCompatibleDC(screen);
    pixels=CreateCompatibleBitmap(screen,960,540); ReleaseDC(window,screen);
    if(!canvas || !pixels) return 0;
    SelectObject(canvas,pixels); SetBkMode(canvas,TRANSPARENT); alive=active=1;
    ShowWindow(window,SW_SHOW); UpdateWindow(window); return 1;
}
int game_poll(void) {
    MSG msg;
    while(PeekMessageW(&msg,NULL,0,0,PM_REMOVE)) {TranslateMessage(&msg); DispatchMessageW(&msg);}
    return alive;
}
void game_caption(const wchar_t *text){SetWindowTextW(window,text);}
void game_icon(const wchar_t *path){
    if(!window || !path || !path[0]) return;
    HICON big=(HICON)LoadImageW(NULL,path,IMAGE_ICON,48,48,LR_LOADFROMFILE);
    HICON sml=(HICON)LoadImageW(NULL,path,IMAGE_ICON,16,16,LR_LOADFROMFILE);
    if(big) SendMessageW(window,WM_SETICON,ICON_BIG,(LPARAM)big);
    if(sml) SendMessageW(window,WM_SETICON,ICON_SMALL,(LPARAM)sml);
}
int game_active(void){return active;}
int game_pressed(void){unsigned k=pressed;pressed=0;return k;}
int game_held(void){return held;}
void game_present(void){HDC dc=GetDC(window);paint(dc);ReleaseDC(window,dc);}
static COLORREF rgb(int c){return RGB((c>>16)&255,(c>>8)&255,c&255);}
void game_box(int x,int y,int w,int h,int col) {
    RECT r={x,y,x+w,y+h}; SetDCBrushColor(canvas,rgb(col));
    FillRect(canvas,&r,(HBRUSH)GetStockObject(DC_BRUSH));
}
void game_box_alpha(int x,int y,int w,int h,int col,int alpha) {
    if(w<=0 || h<=0 || alpha<=0) return;
    if(alpha>=255){ game_box(x,y,w,h,col); return; }
    if(!alphaDC){
        BITMAPINFO bi={0};
        bi.bmiHeader.biSize=sizeof(BITMAPINFOHEADER);
        bi.bmiHeader.biWidth=1; bi.bmiHeader.biHeight=-1;
        bi.bmiHeader.biPlanes=1; bi.bmiHeader.biBitCount=32;
        alphaDC=CreateCompatibleDC(canvas);
        if(!alphaDC) return;
        alphaBmp=CreateDIBSection(alphaDC,&bi,DIB_RGB_COLORS,(void**)&alphaPix,NULL,0);
        if(!alphaBmp){ DeleteDC(alphaDC); alphaDC=NULL; return; }
        SelectObject(alphaDC,alphaBmp);
    }
    unsigned r=(col>>16)&255, g=(col>>8)&255, b=col&255;
    *alphaPix=(255u<<24)|(r<<16)|(g<<8)|b;
    BLENDFUNCTION bf={AC_SRC_OVER,0,(BYTE)alpha,0};
    AlphaBlend(canvas,x,y,w,h,alphaDC,0,0,1,1,bf);
}
void game_label(int x,int y,int size,int col,const wchar_t* s) {
    if(size<1 || size>99) return;
    if(!fonts[size]) fonts[size]=CreateFontW(-size,0,0,0,size>=28?FW_BOLD:FW_MEDIUM,0,0,0,
        DEFAULT_CHARSET,OUT_DEFAULT_PRECIS,CLIP_DEFAULT_PRECIS,ANTIALIASED_QUALITY,
        DEFAULT_PITCH,size>=28?L"Yu Mincho":L"Yu Gothic UI");
    SelectObject(canvas,fonts[size]);SetBkMode(canvas,TRANSPARENT);SetTextColor(canvas,rgb(col));
    TextOutW(canvas,x,y,s,lstrlenW(s));
}
int game_music(const wchar_t* path) {
    if(!path || !path[0]) {PlaySoundW(NULL,NULL,0);return 1;}
    return PlaySoundW(path,NULL,SND_FILENAME|SND_ASYNC|SND_LOOP|SND_NODEFAULT);
}
