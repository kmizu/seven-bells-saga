/* High-craft 48x48 2D top-down JRPG tilemap & building renderer.
   Pre-bakes rich textured tiles onto an offscreen atlas for <1ms/frame rendering. */
#include <windows.h>
#include <math.h>
#include <stdint.h>

extern HDC canvas;
enum { TILE = 48, NTILES = 16 };

static HDC atlasDC;
static HBITMAP atlasBmp;

static COLORREF rgb(uint32_t c) { return RGB((c>>16)&255, (c>>8)&255, c&255); }
static unsigned hash2(int x, int y, int s) {
    unsigned v = (unsigned)x * 374761393u + (unsigned)y * 668265263u + (unsigned)s * 2147483647u;
    v = (v ^ (v >> 13)) * 1274126177u;
    return v ^ (v >> 16);
}
static void frect(HDC dc, int x, int y, int w, int h, uint32_t col) {
    RECT r = { x, y, x + w, y + h };
    SetDCBrushColor(dc, rgb(col));
    FillRect(dc, &r, (HBRUSH)GetStockObject(DC_BRUSH));
}
static void foval(HDC dc, int x, int y, int w, int h, uint32_t col) {
    SelectObject(dc, GetStockObject(DC_BRUSH));
    SelectObject(dc, GetStockObject(NULL_PEN));
    SetDCBrushColor(dc, rgb(col));
    Ellipse(dc, x, y, x + w, y + h);
}

static void bakeAtlas(void) {
    if (atlasDC) return;
    atlasDC = CreateCompatibleDC(canvas);
    if (!atlasDC) return;
    atlasBmp = CreateCompatibleBitmap(canvas, TILE * NTILES, TILE);
    if (!atlasBmp) { DeleteDC(atlasDC); atlasDC = NULL; return; }
    SelectObject(atlasDC, atlasBmp);

    for (int id = 0; id < NTILES; id++) {
        int ox = id * TILE;
        switch (id) {
        case 0: { /* 0: Lush Grassland (草原) */
            frect(atlasDC, ox, 0, TILE, TILE, 0x3b7a4c);
            for (int i = 0; i < 36; i++) {
                unsigned h = hash2(i, 0, 11);
                int gx = ox + (int)(h % (TILE - 4));
                int gy = (int)((h >> 8) % (TILE - 4));
                uint32_t c = (i % 3 == 0) ? 0x4d925b : (i % 3 == 1) ? 0x2f663e : 0x5ca466;
                frect(atlasDC, gx, gy, 3, 2, c);
                if (i % 6 == 0) frect(atlasDC, gx + 1, gy - 2, 2, 3, 0x6cb573);
            }
            break;
        }
        case 1: { /* 1: Dirt / Sandstone Highway (街道) */
            frect(atlasDC, ox, 0, TILE, TILE, 0xa88f68);
            for (int i = 0; i < 32; i++) {
                unsigned h = hash2(i, 1, 19);
                int gx = ox + (int)(h % (TILE - 5));
                int gy = (int)((h >> 8) % (TILE - 4));
                uint32_t c = (i % 3 == 0) ? 0xbc9f75 : (i % 3 == 1) ? 0x8e7754 : 0xcbb38b;
                frect(atlasDC, gx, gy, 4 + (int)(h % 4), 2, c);
            }
            break;
        }
        case 2: { /* 2: Town Cobblestone Plaza (石畳) */
            frect(atlasDC, ox, 0, TILE, TILE, 0x566470);
            for (int row = 0; row < 4; row++) {
                int y = row * 12;
                int shift = (row % 2) * 8;
                for (int col = 0; col < 3; col++) {
                    int x = ox + (col * 16 + shift) % TILE;
                    int w = (x + 14 > ox + TILE) ? (ox + TILE - x) : 14;
                    uint32_t c = ((row + col) % 2 == 0) ? 0x6b7b88 : 0x60707c;
                    frect(atlasDC, x + 1, y + 1, w - 1, 10, c);
                    frect(atlasDC, x + 1, y + 1, w - 1, 2, 0x8294a2);
                }
            }
            break;
        }
        case 3: { /* 3: Shimmering Water / Canal / Sea (水面) */
            frect(atlasDC, ox, 0, TILE, TILE, 0x1d5e7a);
            for (int r = 0; r < 6; r++) {
                int wy = r * 8 + 2;
                int wx = ox + ((r * 13) % 28);
                frect(atlasDC, wx, wy, 14, 2, 0x3888a6);
                frect(atlasDC, wx + 4, wy + 1, 8, 1, 0x6fc4dc);
            }
            break;
        }
        case 4: { /* 4: Wooden Bridge / Pier (木橋・桟橋) */
            frect(atlasDC, ox, 0, TILE, TILE, 0x5e4028);
            for (int p = 0; p < 6; p++) {
                int py = p * 8;
                frect(atlasDC, ox, py + 1, TILE, 6, (p % 2 == 0) ? 0x8f643e : 0x7f5735);
                frect(atlasDC, ox, py + 1, TILE, 1, 0xa87a4e);
            }
            frect(atlasDC, ox, 0, TILE, 3, 0x452d1a);
            frect(atlasDC, ox, TILE - 3, TILE, 3, 0x452d1a);
            break;
        }
        case 5: { /* 5: Forest Pine Tree (森の木) */
            frect(atlasDC, ox, 0, TILE, TILE, 0x326942);
            foval(atlasDC, ox + 6, 30, 36, 15, 0x1d3b28); /* drop shadow */
            frect(atlasDC, ox + 20, 28, 8, 14, 0x5c3e28); /* trunk */
            foval(atlasDC, ox + 4, 12, 40, 24, 0x1f4f32);
            foval(atlasDC, ox + 7, 6, 34, 22, 0x2b6b42);
            foval(atlasDC, ox + 12, 2, 24, 16, 0x418a57);
            foval(atlasDC, ox + 16, 5, 10, 7, 0x62b073);
            break;
        }
        case 6: { /* 6: Golden Desert Sand (砂漠) */
            frect(atlasDC, ox, 0, TILE, TILE, 0xd8b46c);
            for (int r = 0; r < 4; r++) {
                int sy = r * 12 + 4;
                frect(atlasDC, ox + (r % 2) * 8, sy, 28, 2, 0xe8ca86);
                frect(atlasDC, ox + 4 + (r % 2) * 8, sy + 2, 22, 1, 0xbe9a54);
            }
            break;
        }
        case 7: { /* 7: Mountain / Cliff Rock (岩山・崖) */
            frect(atlasDC, ox, 0, TILE, TILE, 0x2e3b46);
            foval(atlasDC, ox + 2, 6, 44, 38, 0x43525e);
            foval(atlasDC, ox + 6, 4, 34, 26, 0x586a78);
            foval(atlasDC, ox + 10, 7, 18, 12, 0x738796);
            frect(atlasDC, ox + 8, 34, 32, 8, 0x26313a);
            break;
        }
        case 8: { /* 8: Ancient Ruins Flagstone (遺跡床) */
            frect(atlasDC, ox, 0, TILE, TILE, 0x394b5c);
            frect(atlasDC, ox + 2, 2, 21, 21, 0x4a5f73);
            frect(atlasDC, ox + 25, 2, 21, 21, 0x44596c);
            frect(atlasDC, ox + 2, 25, 21, 21, 0x44596c);
            frect(atlasDC, ox + 25, 25, 21, 21, 0x4e6478);
            frect(atlasDC, ox + 4, 4, 17, 2, 0x667f96);
            frect(atlasDC, ox + 27, 27, 17, 2, 0x667f96);
            break;
        }
        case 9: { /* 9: Flower Meadow (花畑) */
            frect(atlasDC, ox, 0, TILE, TILE, 0x3e8250);
            for (int i = 0; i < 14; i++) {
                unsigned h = hash2(i, 9, 41);
                int fx = ox + 4 + (int)(h % (TILE - 10));
                int fy = 4 + (int)((h >> 8) % (TILE - 10));
                uint32_t fc = (i % 3 == 0) ? 0xffe678 : (i % 3 == 1) ? 0xff9eb8 : 0xffffff;
                frect(atlasDC, fx, fy, 4, 4, fc);
                frect(atlasDC, fx + 1, fy + 1, 2, 2, 0xffca48);
            }
            break;
        }
        case 10: { /* 10: Building Timber Wall with Warm Window (建物の壁) */
            frect(atlasDC, ox, 0, TILE, TILE, 0xd8cdb8);
            frect(atlasDC, ox, 0, TILE, 5, 0x523b2a);
            frect(atlasDC, ox, TILE - 6, TILE, 6, 0x595e66); /* stone base */
            frect(atlasDC, ox, 0, 5, TILE, 0x5c422e);
            frect(atlasDC, ox + TILE - 5, 0, 5, TILE, 0x5c422e);
            /* Warm glowing amber window */
            frect(atlasDC, ox + 13, 12, 22, 20, 0x3e2c1f);
            frect(atlasDC, ox + 15, 14, 18, 16, 0xffc864);
            frect(atlasDC, ox + 17, 16, 6, 5, 0xfff3c0);
            frect(atlasDC, ox + 23, 14, 2, 16, 0x3e2c1f);
            frect(atlasDC, ox + 15, 21, 18, 2, 0x3e2c1f);
            break;
        }
        case 11: { /* 11: Crimson Tiled Roof (赤瓦屋根) */
            frect(atlasDC, ox, 0, TILE, TILE, 0x7c2f32);
            for (int r = 0; r < 4; r++) {
                int ry = r * 12;
                frect(atlasDC, ox, ry, TILE, 10, (r % 2 == 0) ? 0x9e3f40 : 0x8f3738);
                frect(atlasDC, ox, ry, TILE, 2, 0xc25b55);
                for (int c = 0; c < 4; c++) {
                    frect(atlasDC, ox + c * 12 + (r % 2) * 6, ry, 2, 10, 0x632225);
                }
            }
            frect(atlasDC, ox, TILE - 3, TILE, 3, 0x3b181b);
            break;
        }
        case 12: { /* 12: Azure Slate Roof (蒼瓦屋根) */
            frect(atlasDC, ox, 0, TILE, TILE, 0x26435c);
            for (int r = 0; r < 4; r++) {
                int ry = r * 12;
                frect(atlasDC, ox, ry, TILE, 10, (r % 2 == 0) ? 0x345b7a : 0x2d506b);
                frect(atlasDC, ox, ry, TILE, 2, 0x5282a6);
                for (int c = 0; c < 4; c++) {
                    frect(atlasDC, ox + c * 12 + (r % 2) * 6, ry, 2, 10, 0x1b3042);
                }
            }
            frect(atlasDC, ox, TILE - 3, TILE, 3, 0x142230);
            break;
        }
        case 13: { /* 13: Building Doorway (建物入口) */
            frect(atlasDC, ox, 0, TILE, TILE, 0x62707c);
            frect(atlasDC, ox, 0, TILE, 12, 0xd8cdb8);
            frect(atlasDC, ox + 8, 4, 32, 40, 0x3b2618);
            frect(atlasDC, ox + 11, 7, 26, 36, 0x734a2c);
            frect(atlasDC, ox + 14, 10, 20, 12, 0xffd27a); /* warm transom light */
            frect(atlasDC, ox + 30, 26, 4, 4, 0xf4c06c);   /* brass doorknob */
            break;
        }
        case 14: { /* 14: Town Gate / Road Arch (街の出入口) */
            frect(atlasDC, ox, 0, TILE, TILE, 0xa88f68);
            frect(atlasDC, ox + 4, 6, 40, 36, 0xc9b288);
            frect(atlasDC, ox, 2, 8, 44, 0x5d6c78);
            frect(atlasDC, ox + 40, 2, 8, 44, 0x5d6c78);
            frect(atlasDC, ox + 2, 4, 4, 8, 0xf4c06c);
            frect(atlasDC, ox + 42, 4, 4, 8, 0xf4c06c);
            break;
        }
        default: { /* 15: Bronze Bell Monument (蒼鐘の台座) */
            frect(atlasDC, ox, 0, TILE, TILE, 0x394b5c);
            foval(atlasDC, ox + 4, 4, 40, 40, 0x52687c);
            foval(atlasDC, ox + 10, 8, 28, 28, 0xd9a24e);
            foval(atlasDC, ox + 15, 12, 14, 14, 0xffe494);
            break;
        }
        }
    }
}

void tile_draw(int tileId, int sx, int sy, int frame) {
    if (tileId < 0 || tileId >= NTILES) tileId = 0;
    if (!atlasDC) bakeAtlas();
    if (!atlasDC) return;
    BitBlt(canvas, sx, sy, TILE, TILE, atlasDC, tileId * TILE, 0, SRCCOPY);
    /* Subtle live water shimmer animation */
    if (tileId == 3) {
        int wave = ((frame / 14) + (sx / 48) + (sy / 48)) % 4;
        frect(canvas, sx + 6 + wave * 6, sy + 14 + (wave % 2) * 14, 12, 2, 0x8ce2f5);
    }
}
