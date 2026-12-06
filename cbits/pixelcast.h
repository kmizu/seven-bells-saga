/* Hand-pixelled stage actors.  Parts are painted on an integer sprite surface,
   then sampled with a colour key.  A pose can move armour under the collar
   without stretching a pixel in its embroidery or facial features. */
static Color cloth(unsigned char c){
    switch(c){
    case '#':return 0x1d1b2a; case 'o':return 0x302737;
    case 'h':return 0x222331; case 'j':return 0x373340;
    case 'k':return 0x58505a; case 'l':return 0x978070;
    case 'H':return 0x253344; case 'J':return 0x345568;
    case 'K':return 0x508091; case 'L':return 0x89b0b2;
    case '1':return 0x35272a; case '2':return 0x5c3934;
    case '3':return 0x87513e; case '4':return 0xc48455;
    case 'd':return 0x995b5b; case 's':return 0xc98070;
    case 'f':return 0xedaa86; case 'p':return 0xffcf9d;
    case 'y':return 0xffe2b3; case 'w':return 0xfff2dc;
    case 'r':return 0x79283f; case 'R':return 0xb23745;
    case 'v':return 0xdc554c; case 'V':return 0xff8261;
    case 'n':return 0x2c4a55; case 't':return 0x346a70;
    case 'T':return 0x519895; case 'U':return 0x8bc8b3;
    case 'b':return 0x53414b; case 'B':return 0x785768;
    case 'C':return 0xa0727d; case 'e':return 0x6c4b41;
    case 'E':return 0xa57856; case 'g':return 0xb98a53;
    case 'G':return 0xe6b56f; case 'A':return 0xffdc8f;
    case 'i':return 0x526071; case 'I':return 0x85929a;
    case 'S':return 0xbac5bd; case 'a':return 0xe1e8cb;
    default:return 0xff00dd;
    }
}
static void pixels(Ink g,int x,int y,const char *const rows[]){
    for(int dy=0;rows[dy];dy++){
        const char *row=rows[dy];
        for(int i=0;row[i];){
            char c=row[i];int j=i+1;while(row[j]==c)j++;
            if(c!='.')rect(g,cloth(c),x+i,y+dy,j-i,1);
            i=j;
        }
    }
}
/* The far eye is one pixel narrower than the near eye in this three-quarter
   portrait.  Highlights are separate from the upper lash (never a black dot). */
static const char *const akariHead[]={
".........####....##...",
"......###hhho####ho#..",
"....##hjjjjjhhhjjjh#..",
"...#hjjkkjjjjjhhhho#..",
"..#hjjkkllkkjjjkko#...",
".#hjjkkkllkkkjkjjjh#..",
".#jjkkjjjkkkjjhjjjhh#.",
"#hjjkhhhhjkkjhjjjkkh#.",
"#hjjhhjkjjhkjjhjjjkh#.",
"#hjjhjkllkjjhshjkkjh#.",
".#hjhhjkkjjhffojjjhh#.",
".#hhjhhjjhhffpfhhofo#.",
".#hjhjhhooddfpfppdso..",
".#hjhohso###fpf#o#o#..",
"..#hojsdww#Tpppsw#Uo..",
"..#hhdssfLUUpppfwTU...",
"...ohdsffpsppppffpf...",
"....#sdsssffppppfds...",
".....#ssssfppppppp....",
".....#hojssfppsdp.....",
".....oho#dsffppp......",
"......oo.ddssff.......",
".........sdsss........",
".........sfffs........",NULL};
static const char *const nagiHead[]={
"........#....##.......",
".......#2#..#23o......",
"....###332##233#......",
"...#134433223331##....",
"..#233444433333222#...",
"##1333333433433332#...",
".#12233322333333321#..",
".#22322233222232221#..",
"#1223234322333232221#.",
"#1222234221322d2211#..",
".#11222321d221p212o...",
"..o121221ff21ppf1ff...",
"..#11121ddffpppddsf...",
"..#21dso###fppf#o#o...",
"...o2dsww#Gffppsw#G...",
"...o1dsfpGAppppfwGA...",
"....#dssffsfpppfppf...",
"....#1dsffpppppppf....",
".....#ddsffppdspf.....",
"......#dsssffppp......",
".......dsssssff.......",
".......ddssss.........",
"........sfffs.........",NULL};
static const char *const akariBody[]={
"......##ddss##.......",
".....#rRvvvRRr##.....",
"...##RVVVvvvRRRro....",
"..#vgGRvvvvvRRvRro...",
".#rrgAGRRRvvRvgGro...",
"#rrr#GoRrrrrRgAiro...",
".#rr#ho##rrr#GSIi#...",
"..##oBBCBB###iSaIo...",
"...#BCBBCbbIIaSSio...",
"...#BCCbcbbIgGSIo....",
"...oBbBCbbbGAgSio....",
"....obBBbegGgiIo.....",
"....obbeEGSIiiIo.....",
"...#eEEGGeGGSSIo.....",
"...#GGGgeEGeEEGo.....",
"..#bBbiin##gA#bbo....",
"..#bBBiiin###bbCBo...",
".#bBCBtiinnbBbbBbo...",
".#BCBbnniiioBCbbBbo..",
"#BCBB#nnniioBCBbBbo..",
"#BCbbo#nnIIioBBbbbbo.",
".#bboo#niISiobBbbbo..",
"..##...##ii#..####...",NULL};
static const char *const nagiBody[]={
"......##ddss##......",
".....#nTUUTTTn#.....",
"...##tTUUUTTttn##...",
"..#tTgGTTTTtttttto..",
".#tTgAGtTtttttTtto..",
"#tttgGTnnnttTGGnno..",
"#nntttn###nnGAg#o...",
".##nnoibbb##ggIIo...",
"...obbbBBbbGESSio...",
"...obBBCCbGEbbbio...",
"...#bCBBbGEbBbbio...",
"...#bBbGEbbbBbbi#...",
"...obbGgEebbbbiio...",
"...oeEEeEEEGGeGeo...",
"..#gGeeb##gAG#Gg#...",
"..#tTTtnn#GG#bbbo...",
".#nTTTtnnn##nbbbbo..",
".#nTTtttnnnnniBbbo..",
"#nttTtttnnnnnibBBbo.",
"#nnttttnninnniBbbbo.",
".#nnntnnnInnni#bbo..",
"..##nnnniIin##.##...",
"....######..........",NULL};
static const char *const pony[]={
"................###...",
".............###jkk#..",
"..........###hjkllkj#.",
"........##hjjjkkkkjh#.",
"......##jjkkjjjjhhho#.",
".....#hjkllkjhho###...",
"...##hjjkkjjhho#......",
"..#hhjjjjjhoo##.......",
".#oohjjhoo##..........",
"#oohhoo###............",
"..oo###...............",NULL};
static void capeTails(Ink g,int brother,int wind,int recoil){
    int fx=-18-wind,fy=brother?-25:-20;
    Color dark=cloth(brother?'n':'r'),mid=cloth(brother?'t':'R'),lit=cloth(brother?'T':'v'),hi=cloth(brother?'U':'V');
    SHAPE(g,cloth('#'),-4,-40,-12,-40,-16,-35,fx-1,fy-5,fx-8,fy,fx-5,fy,fx-13,fy+8,fx-3,fy+4,fx-6,fy+8,fx+2,fy+5,-8,-16,-1,-27);
    SHAPE(g,dark,-7,-39,-12,-38,-17,-32,fx-9,fy+5,fx-3,fy+2,fx-5,fy+6,fx+4,fy+3,-6,-21,-2,-28);
    SHAPE(g,mid,-8,-39,-13,-36,fx-1,fy-6,fx-9,fy+5,fx,fy,fx+5,fy-2,-7,-26);
    SHAPE(g,lit,-12,-38,-14,-34,fx-5,fy+1,fx+1,fy-2,-11,-28,-7,-35);
    line(g,hi,-11,-36,fx-2,fy-3);
    int low=-10-wind/2-recoil;
    SHAPE(g,cloth('#'),-4,-34,-10,-26,low-5,-11,low-10,-7,low-1,-8,low-2,-4,4,-13,6,-26);
    SHAPE(g,dark,-3,-33,-8,-26,low-5,-12,low-8,-9,low-1,-11,low,-7,2,-14,4,-26);
    SHAPE(g,mid,-4,-29,-8,-20,low-2,-12,low-1,-10,0,-17,2,-26);
    line(g,cloth('g'),low-5,-11,low-1,-13);
}
static void greave(Ink g,int x,int y,int kx,int ky,int fx,int fy,int front,int boy){
    Color shadow=cloth(front?'b':'o'),light=cloth(front?(boy?'i':'B'):'b');
    stroke(g,cloth('#'),x,y,kx,ky,8);stroke(g,shadow,x,y,kx,ky,6);
    stroke(g,light,x-1,y,kx-1,ky,3);stroke(g,cloth('#'),kx,ky,fx,fy-3,7);
    stroke(g,cloth('e'),kx,ky,fx,fy-4,5);stroke(g,cloth(front?'I':'i'),kx-1,ky+1,fx-1,fy-6,3);
    stroke(g,cloth(front?'a':'I'),kx-2,ky+1,kx,ky+4,1);
    stroke(g,cloth('g'),fx-3,fy-6,fx+2,fy-7,1);
    SHAPE(g,cloth('#'),fx-3,fy-5,fx+2,fy-5,fx+4,fy-3,fx+7,fy-2,fx+8,fy,fx+7,fy+1,fx-4,fy+1);
    SHAPE(g,cloth(front?'e':'b'),fx-3,fy-5,fx+1,fy-4,fx+3,fy-2,fx+6,fy-1,fx+6,fy,fx-3,fy);
    rect(g,cloth(front?'G':'g'),fx+3,fy-2,3,1);
}
static void gauntlet(Ink g,int shoulder,int sy,int elbow,int ey,int hand,int hy,int boy){
    stroke(g,cloth('#'),shoulder,sy,elbow,ey,7);stroke(g,cloth('b'),shoulder,sy,elbow,ey,5);
    stroke(g,cloth(boy?'t':'R'),shoulder-1,sy,elbow-1,ey,3);
    SHAPE(g,cloth('i'),shoulder-4,sy-2,shoulder,sy-4,shoulder+4,sy-1,shoulder+3,sy+2,shoulder-3,sy+2);
    line(g,cloth('S'),shoulder-3,sy-2,shoulder+1,sy-3);rect(g,cloth('A'),shoulder+2,sy,1,1);
    stroke(g,cloth('#'),elbow,ey,hand,hy,6);stroke(g,cloth('i'),elbow,ey,hand,hy,4);
    stroke(g,cloth('S'),elbow,ey-1,hand-1,hy-1,2);
    rect(g,cloth('e'),hand-2,hy-2,5,4);rect(g,cloth('f'),hand-1,hy-2,3,2);
}
static void filament(Ink g,double x,double y,double dx,double dy,double ax,double ay,double bx,double by,Color color,double thickness){
    stroke(g,color,x+ax*dx-ay*dy,y+ax*dy+ay*dx,x+bx*dx-by*dy,y+bx*dy+by*dx,thickness);
}
static void sabre(Ink g,int x,int y,double angle){
    double dx=cos(angle),dy=sin(angle);
    static const int blade[][2]={{4,-1},{11,-2},{22,-2},{32,-3},{41,-6},{38,-2},{31,1},{15,3},{6,2}};
    int xy[18];for(int i=0;i<9;i++){xy[2*i]=(int)lround(x+dx*blade[i][0]-dy*blade[i][1]);xy[2*i+1]=(int)lround(y+dy*blade[i][0]+dx*blade[i][1]);}
    shape(g,cloth('#'),xy,9);
    filament(g,x,y,dx,dy,6,0,29,-1,cloth('I'),4);
    filament(g,x,y,dx,dy,9,-1,31,-2,cloth('a'),2);
    filament(g,x,y,dx,dy,29,-1,39,-5,cloth('w'),1);
    filament(g,x,y,dx,dy,7,1,15,1,cloth('G'),1);
    filament(g,x,y,dx,dy,-5,0,4,0,cloth('e'),3);
    filament(g,x,y,dx,dy,3,-4,4,4,cloth('G'),2);
    filament(g,x,y,dx,dy,4,4,-3,4,cloth('A'),1);
    filament(g,x,y,dx,dy,-3,4,-5,1,cloth('G'),1);
    oval(g,cloth('A'),x-5*dx-1,y-5*dy-1,3,3);
}
static void mallet(Ink g,int x,int y,double angle,double length){
    double dx=cos(angle),dy=sin(angle);
    filament(g,x,y,dx,dy,-7,0,length,0,cloth('#'),4);
    filament(g,x,y,dx,dy,-6,0,length,0,cloth('E'),2);
    for(int i=-4;i<16;i+=4)filament(g,x,y,dx,dy,i,-1,i+1,1,cloth('A'),1);
    static const int silhouette[][2]={{-6,-10},{-4,-13},{4,-13},{6,-10},{4,-8},{5,-5},{6,5},{8,8},{7,12},{-4,14},{-8,11},{-8,8},{-5,6},{-5,-7}};
    int xy[28];for(int i=0;i<14;i++){double a=length+silhouette[i][0],b=silhouette[i][1];xy[2*i]=(int)lround(x+dx*a-dy*b);xy[2*i+1]=(int)lround(y+dy*a+dx*b);}
    shape(g,cloth('#'),xy,14);
    filament(g,x,y,dx,dy,length,-10,length,10,cloth('i'),9);
    filament(g,x,y,dx,dy,length+2,-9,length+2,9,cloth('I'),3);
    filament(g,x,y,dx,dy,length-1,-10,length-1,10,cloth('n'),4);
    for(int sign=-1;sign<=1;sign+=2){
        filament(g,x,y,dx,dy,length-4,sign*10,length+4,sign*10,cloth('G'),3);
        filament(g,x,y,dx,dy,length-4,sign*12,length+3,sign*12,cloth('A'),1);
        filament(g,x,y,dx,dy,length-4,sign*6,length+3,sign*6,cloth('g'),2);
    }
    double cx=x+length*dx,cy=y+length*dy;
    oval(g,cloth('e'),cx-3,cy-3,7,7);oval(g,cloth('G'),cx-2,cy-2,5,5);rect(g,cloth('a'),cx,cy-1,2,2);
}
static void pixelHuman(Ink g,int boy,int pose,int frame){
    double walk=sin(frame*.24);
    int stride=pose==1?(int)lround(walk*7):0;
    int attack=pose==2&&frame<29,windup=attack&&frame<10,follow=attack&&!windup;
    int guard=pose==4,hit=pose==3;
    int wind=(int)lround(2+sin(frame*.13)*2)+(follow?9:pose==1?4:0);
    int shift=hit?-3:windup?-4:follow?8:guard?-1:0;
    int dy=guard?4:follow?2:pose==1?(int)(-fabs(walk)*2):((frame/19)%2);
    greave(g,-4,-21+dy,-6-stride/2,-10,-7-stride-(follow?4:0),stride>0?-2:0,0,boy);
    greave(g,3,-22+dy,5+stride/2+shift,-11,5+stride+shift,stride<0?-2:0,1,boy);
    Ink t=place(g,shift,dy,1);
    capeTails(t,boy,wind,hit?1:0);
    if(!boy){
        int tail=-24-wind/2;
        SHAPE(t,cloth('h'),-9,-52,tail+6,-51,tail,-47,tail-5,-39,tail-8,-35,tail-5,-36,tail-9,-31,tail-3,-34,tail+4,-45,-9,-49);
        line(t,cloth('k'),tail+1,-46,tail-5,-37);
        line(t,cloth('R'),-11,-53,tail+1,-49);line(t,cloth('v'),tail+1,-49,tail-4,-43);
        pixels(t,tail,-56+(windup?-2:0),pony);
        SHAPE(t,cloth('R'),-8,-54,-12,-56,-18,-59,-15,-55,-23,-54-wind/4,-18,-52,-11,-53);
        line(t,cloth('G'),-11,-55,-8,-55);
    }
    pixels(t,-10,-42,boy?nagiBody:akariBody);
    /* Scabbard and utility roll hang at the far hip. */
    if(!boy){
        stroke(t,cloth('#'),-4,-24,-20,-9,4);stroke(t,cloth('i'),-4,-24,-20,-9,2);
        rect(t,cloth('A'),-21,-9,3,2);
    }else{rect(t,cloth('e'),-9,-25,7,6);rect(t,cloth('G'),-8,-25,6,2);rect(t,cloth('A'),-5,-22,2,2);}
    pixels(t,boy?-8:-10,-62,boy?nagiHead:akariHead);
    if(!boy){
        /* Copper hair comb pins the lifted sidelock back from her eye. */
        line(t,cloth('g'),-7,-53,-4,-56);rect(t,cloth('A'),-6,-54,2,1);
    }
    if(!boy){rect(t,cloth('G'),-6,-45,1,3);rect(t,cloth('A'),-7,-43,2,2);}
    int hx=guard?5:windup?-3:follow?15:8,hy=guard?-34:windup?-44:follow?-27:-27;
    double angle=boy?(guard?-1.26:windup?-2.02:follow?.17:-2.52):
                     (guard?-1.35:windup?-2.12:follow?-.19:-.72);
    if(!boy)sabre(t,hx,hy,angle);else mallet(t,hx,hy,angle,(!attack && !guard)?34:27);
    if(boy && !guard){
        int gripX=hx+(int)lround(cos(angle)*10),gripY=hy+(int)lround(sin(angle)*10);
        stroke(t,cloth('#'),-4,-35,gripX,gripY,5);
        stroke(t,cloth('t'),-4,-36,gripX,gripY,3);
        rect(t,cloth('G'),gripX-2,gripY-2,4,2);
        line(t,cloth('S'),-4,-35,-2,-33);
    }
    gauntlet(t,4,-38,windup?-4:follow?5:1,windup?-34:-31,hx,hy,boy);
    if(guard){
        stroke(t,cloth('i'),-4,-36,5,-32,4);stroke(t,cloth('a'),-4,-37,3,-34,1);
    }
}
static const char *const wolfMask[]={
"...........##....##.",
"..........#IG#..#io.",
".........#ISG#.#iIo.",
"........#ISaGi#ISIo.",
".......#SaaaSGISIo..",
".....##IISaaSISSi#..",
"...##ISSSSSIGISIo...",
"..#SIaaSIIIGggSi#...",
".#ISSSSII#GAvGi#....",
"#iISaSSo#ARvA#i#....",
"#ooiIISaaSGGSio.....",
"..#oISSSSIiiS#......",
"...##iiSSo#S#.......",
".....#sa#o#S#.......",
"......#s#.##........",
".......#............",NULL};
static void claw(Ink g,int x,int y,int end,int lift){
    SHAPE(g,cloth('#'),x-3,y-2,x+4,y-2,end+4,lift-1,end,lift+2,end-7,lift+2,end-8,lift,end-3,lift-2);
    line(g,cloth('I'),end-5,lift,end,lift-1);rect(g,cloth('a'),end-7,lift,2,1);
    rect(g,cloth('G'),end-3,lift+1,2,1);
}
static void wolf(Ink g,int pose,int frame){
    double run=sin(frame*.19);int pounce=pose==2&&frame>=8&&frame<22;
    int stride=pose==1?(int)(run*4):0;
    Ink t=place(g,pounce?-4:0,(int)(sin(frame*.1)*1.4),1);
    for(int j=0;j<4;j++){
        int x=j<2?-12:12, knee=x+(j<2?-4:7)+(j%2?3:-2),foot=knee+(j%2?stride+3:-stride-4);
        int y=-17+(j%2?0:-2);
        if(pounce){knee+=j<2?-6:2;foot+=j<2?-9:6;}
        stroke(t,cloth('#'),x,y,knee,-9,6);stroke(t,cloth(j%2?'J':'H'),x,y,knee,-9,4);
        stroke(t,cloth('H'),knee,-9,foot,-3,4);stroke(t,cloth('G'),knee-2,-9,knee+2,-10,1);
        claw(t,foot,-5,foot-1,-2);
    }
    int wag=(int)(sin(frame*.15)*3);
    SHAPE(t,cloth('#'),8,-29,19,-28,26,-33,31,-43-wag,30,-48-wag,35,-43-wag,36,-32,30,-23,33,-26,30,-19,23,-16,15,-18);
    SHAPE(t,cloth('J'),13,-26,22,-26,31,-36,33,-44-wag,34,-34,30,-28,23,-21,29,-23,25,-19,18,-19);
    line(t,cloth('L'),20,-24,30,-33);
    SHAPE(t,cloth('#'),-20,-32,-12,-39,-2,-39,13,-33,21,-30,21,-22,14,-15,5,-16,-3,-20,-10,-17,-21,-19,-26,-25);
    SHAPE(t,cloth('H'),-20,-30,-10,-36,-1,-36,14,-30,19,-28,17,-21,12,-17,4,-19,-3,-23,-13,-20,-22,-24);
    /* Layered river scales cascade from the neck down the back. */
    for(int i=4;i>=0;i--){
        int x=-16+i*7,y=-35+(i>0?i:2);
        SHAPE(t,cloth('#'),x-5,y+1,x+1,y-5,x+7,y-4,x+8,y,x+4,y+8,x-4,y+11,x-2,y+5);
        SHAPE(t,cloth(i%2?'J':'t'),x-3,y,x+1,y-3,x+6,y-3,x+6,y+1,x+1,y+7,x-2,y+8,x,y+3);
        line(t,cloth('U'),x-3,y+1,x+1,y-3);line(t,cloth('K'),x+2,y-2,x+5,y-1);
        rect(t,cloth('G'),x+2,y+1,2,2);
    }
    if(pounce){
        SHAPE(t,cloth('H'),-32,-34,-21,-35,-16,-30,-24,-27,-36,-27);
        SHAPE(t,cloth('r'),-39,-32,-26,-33,-26,-29,-36,-27,-39,-28);
        SHAPE(t,cloth('S'),-39,-31,-36,-29,-31,-29,-34,-27,-39,-27);
        rect(t,cloth('a'),-35,-31,1,2);
    }
    pixels(t,pounce?-39:-33,pounce?-44:-46,wolfMask);
    for(int i=0;i<3;i++){
        int x=-17+i*3,y=-30+i;
        SHAPE(t,cloth(i%2?'R':'v'),x,y,x+3,y-1,x+1,y+8+i,x-3,y+11+i,x-1,y+5);
    }
    line(t,cloth('a'),-29,-33,-32,-32);
}
static void feather(Ink g,int x,int y,int u,int v,int w,Color base,Color light){
    int side=u<x?-1:1;
    SHAPE(g,cloth('#'),x-w,y-1,x+w,y-2,u+side*2,v+3,u,v,u-side*w,v+3,x-2*w,y+4);
    SHAPE(g,base,x-w+1,y,x+w-1,y-1,u+side,v+4,u,v+1,u-side*(w-1),v+4,x-w,y+2);
    line(g,light,x,y,u,v+4);
}
static void kestrel(Ink g,int pose,int frame){
    int flap=(int)(sin(frame*.16)*4);int dive=pose==2&&frame>=8&&frame<22;
    Ink t=place(g,dive?-3:0,flap/2,1);
    for(int i=0;i<2;i++){
        int x=i*7;
        if(dive){x+=8;}
        stroke(t,cloth('e'),x,-20,x+4,-11,3);stroke(t,cloth('G'),x+4,-12,x-2,-3,2);
        line(t,cloth('A'),x-2,-3,x-9,-1);line(t,cloth('g'),x-2,-3,x+1,0);
    }
    for(int i=3;i>=0;i--)feather(t,4+i,-23,25+i*3,-29-i*3,2,cloth(i%2?'t':'J'),cloth('U'));
    SHAPE(t,cloth('#'),-12,-32,-7,-38,1,-40,11,-36,16,-28,10,-22,-1,-18,-10,-20,-15,-27);
    SHAPE(t,cloth('I'),-12,-31,-7,-36,0,-37,10,-33,11,-28,7,-23,-1,-20,-9,-22);
    SHAPE(t,cloth('a'),-12,-30,-5,-32,2,-30,1,-26,-5,-22,-10,-24);
    for(int i=4;i>=0;i--){
        int x=-2+i*2,peak=dive?-57-i*2:-45-i*2-flap;
        feather(t,x,-28+i/2,4+i*5,peak,3,cloth(i%2?'J':'t'),cloth(i%2?'L':'T'));
        line(t,cloth('G'),x+3,-34,6+i*4,-41-i-flap);
    }
    if(dive){
        SHAPE(t,cloth('#'),-9,-30,-19,-37,-28,-41,-31,-40,-34,-43,-30,-48,-23,-47,-22,-43,-14,-40,-7,-34);
        SHAPE(t,cloth('S'),-10,-31,-19,-38,-27,-43,-25,-45,-22,-42,-14,-38,-9,-34);
        SHAPE(t,cloth('v'),-34,-44,-31,-48,-26,-48,-22,-51,-24,-46,-21,-47,-26,-43);
        SHAPE(t,cloth('G'),-32,-45,-49,-42,-35,-42,-29,-43);
        rect(t,cloth('#'),-32,-46,4,2);rect(t,cloth('A'),-32,-46,2,1);
    }else{
    SHAPE(t,cloth('#'),-15,-26,-19,-32,-18,-39,-20,-43,-19,-47,-13,-46,-11,-41,-13,-36,-10,-31,-8,-28);
    SHAPE(t,cloth('S'),-14,-28,-17,-33,-16,-40,-18,-44,-16,-46,-13,-44,-13,-41,-14,-36,-11,-31);
    line(t,cloth('a'),-15,-41,-16,-33);
    SHAPE(t,cloth('R'),-20,-44,-21,-48,-17,-52,-12,-50,-8,-54,-7,-52,-10,-46,-7,-47,-12,-43);
    SHAPE(t,cloth('V'),-20,-48,-16,-50,-13,-49,-9,-52,-12,-47);
    SHAPE(t,cloth('e'),-19,-47,-32,-43,-33,-42,-21,-43,-17,-44);
    line(t,cloth('A'),-30,-43,-21,-46);rect(t,cloth('#'),-19,-47,4,2);rect(t,cloth('A'),-18,-47,1,1);
    }
    for(int j=0;j<3;j++)rect(t,cloth('G'),-7+j*3,-26+j,2,1);
}
static const char *const divingHelm[]={
"...........##gg##..........",
".........##gGIIGg##........",
"........#gGIEEEIIGG#.......",
"......##GGSIIggIIGAG##.....",
".....#gGAgIGgggGGGGGGg#....",
"....#gGGSIGggEEgGGggGGg#...",
"...#ggIGIGeEeeEGGGgEGGg#...",
"...#gGIIGEeEEEgGAGGgGGIg#..",
"..#gGISGEEEGGGAAGGGGGSIg#..",
"..#gGIGegGAAAGGggEGGGSIg#..",
".#gAGGEgGGeIIIIGGgEggGISg#.",
".#gAGgGGeiIInniiIGGgEGSig#.",
".#gGGgGeIInn##nnnISGGGGig#.",
".#gSGGeiIn#rRRrn#nISGGGSI#.",
".#GSGGeIn#rvVAVRo#nIGGSIi#.",
".#GSGGeIn#RVwAAvo#nIGGGIi#.",
".#gIGGeiIn#vVAvr#nISGGII#..",
"..#gIGGGeIInrrnnISGGGGIi#..",
"..#gIGGgGGgISSISSgGGGGIo#..",
"...#GSIggGGGGGGGGGgGISI#...",
"...#gGISIGgGeEEgEGGSIIG#...",
"....#gGIISIiIggISSSIGg#....",
".....#GGgGSSISSSSIGGg#.....",
"......#egGGGggggGGgG#......",
".......##egGGGGGGg##.......",
".........##eeee##..........",NULL};
static void pauldron(Ink t,int x,int y){
    SHAPE(t,cloth('#'),x-13,y+4,x-12,y-4,x-7,y-9,x+2,y-10,x+9,y-6,x+13,y+1,x+10,y+6,x,y+8);
    SHAPE(t,cloth('i'),x-11,y+3,x-10,y-3,x-6,y-7,x+2,y-8,x+8,y-5,x+11,y+1,x+9,y+4,x,y+6);
    SHAPE(t,cloth('I'),x-9,y-3,x-5,y-6,x+2,y-6,x-1,y-4,x-5,y+2,x-9,y+1);
    line(t,cloth('G'),x-10,y+2,x-2,y+5);line(t,cloth('g'),x-2,y+5,x+10,y+2);
    rect(t,cloth('A'),x-8,y-2,2,2);rect(t,cloth('S'),x+6,y-2,2,2);
}
static void diver(Ink g,int pose,int frame){
    int swell=(int)(sin(frame*.075)*1.4);
    int strike=pose==2&&frame>=8&&frame<23;
    Ink t=place(g,strike?-3:0,swell,1);
    for(int j=0;j<2;j++){
        int x=j?13:-13;
        SHAPE(t,cloth('#'),x-8,-34,x+8,-34,x+10,-25,x+7,-17,x+8,-7,x+12,-4,x+12,0,x-14,0,x-16,-3,x-12,-7,x-8,-8,x-9,-17,x-11,-23);
        SHAPE(t,cloth('i'),x-7,-32,x+6,-31,x+7,-25,x+4,-19,x+5,-7,x-4,-6,x-7,-11,x-7,-18,x-9,-23);
        SHAPE(t,cloth('I'),x-8,-25,x-5,-29,x+4,-27,x+6,-23,x+1,-20,x-6,-21);
        line(t,cloth('S'),x-7,-25,x-4,-27);line(t,cloth('G'),x-7,-18,x+4,-19);
        rect(t,cloth('g'),x-5,-11,9,2);line(t,cloth('I'),x-10,-5,x+3,-7);
        line(t,cloth('G'),x-13,-2,x+8,-2);
        for(int k=0;k<3;k++){
            rect(t,cloth(k%2?'S':'I'),x-5+k*4,-23,2,2);
            line(t,cloth('J'),x-3+k*3,-17,x-4+k*3,-13);
        }
        rect(t,cloth('S'),x-8,-4,3,1);
    }
    SHAPE(t,cloth('#'),-29,-57,-23,-68,-12,-72,12,-71,25,-65,28,-54,20,-37,22,-27,12,-23,-11,-23,-23,-29,-21,-37);
    SHAPE(t,cloth('H'),-26,-56,-22,-65,-9,-68,10,-68,22,-63,24,-55,17,-39,18,-29,9,-26,-10,-26,-19,-30,-18,-39);
    for(int j=-2;j<=2;j++){
        int x=j*8,y=abs(j)*-2;
        SHAPE(t,cloth('#'),x-5,-42+y,x+4,-44+y,x+6,-29+y,x+3,-24+y,x-5,-25+y,x-7,-31+y);
        SHAPE(t,cloth(j%2?'i':'e'),x-4,-41+y,x+3,-42+y,x+4,-30+y,x+2,-26+y,x-4,-27+y,x-5,-31+y);
        line(t,cloth('G'),x-4,-38+y,x+3,-39+y);line(t,cloth('I'),x-3,-35+y,x+2,-36+y);
        rect(t,cloth('A'),x-3,-29+y,2,2);
    }
    for(int i=0;i<3;i++){
        SHAPE(t,cloth(i%2?'i':'J'),-21+i*2,-58+i*5,-7,-55+i*4,0,-51+i*4,-4,-48+i*4,-19+i*2,-52+i*4);
        line(t,cloth('S'),-20+i*2,-58+i*5,-8,-55+i*4);
        line(t,cloth('g'),4,-54+i*4,20-i*2,-59+i*5);
    }
    oval(t,cloth('#'),-8,-57,16,16);oval(t,cloth('g'),-7,-56,14,14);
    oval(t,cloth('e'),-5,-54,10,10);oval(t,cloth('r'),-4,-53,8,8);
    SHAPE(t,cloth('V'),-4,-49,0,-53,4,-49,0,-46);rect(t,cloth('A'),-1,-51,2,3);
    for(int j=0;j<2;j++){
        int ss=j?1:-1,sx=ss*23,ex=ss*30,fx=j?30:(strike?-44:-32),fy=j?-37:(strike?-47:-34);
        stroke(t,cloth('#'),sx,-58,ex,-46,12);stroke(t,cloth('J'),sx,-59,ex,-46,9);
        stroke(t,cloth('#'),ex,-46,fx,fy,11);stroke(t,cloth('i'),ex,-46,fx,fy,8);
        for(int i=0;i<3;i++)stroke(t,cloth(i%2?'I':'g'),ex-4,-47+i*3,ex+3,-49+i*3,2);
        pauldron(t,sx,-60);
        if(!j)mallet(t,fx,fy,strike?-2.88:-2.12,25);
        rect(t,cloth('#'),fx-5,fy-2,10,7);rect(t,cloth('e'),fx-4,fy-2,8,5);
        for(int i=0;i<3;i++)rect(t,cloth('g'),fx-3+i*2,fy-1,1,3);
    }
    /* Collar rivets, braided hoses and the salt-streaked bronze faceplate. */
    for(int j=0;j<2;j++){
        int sign=j?1:-1;for(int i=0;i<9;i++){
            int x=sign*(12+i),y=-66+(int)(sin(i*.4)*4);
            rect(t,cloth('#'),x-1,y,3,4);rect(t,cloth(i%2?'g':'E'),x,y+1,2,2);
        }
    }
    pixels(t,-16,-87,divingHelm);
    /* A brass snorkel rises from the side of the porthole helmet. */
    stroke(t,cloth('#'),8,-71,11,-84,6);
    stroke(t,cloth('I'),8,-71,11,-84,3);
    stroke(t,cloth('#'),11,-84,16,-86,5);
    stroke(t,cloth('g'),11,-84,16,-86,3);
    rect(t,cloth('A'),10,-82,3,1);
    oval(t,cloth('#'),5,-74,10,9);
    oval(t,cloth('g'),6,-73,8,7);
    oval(t,cloth('J'),8,-72,5,5);
    rect(t,cloth('S'),9,-71,2,1);
    for(int i=0;i<4;i++)rect(t,cloth(i%2?'G':'I'),-11+i*3,-66,2,1);
    SHAPE(t,cloth('t'),12,-78,16,-76,18,-72,17,-64,21,-59,17,-60,14,-65,15,-72);
    line(t,cloth('U'),15,-74,16,-68);
    int wave=(int)(sin(frame*.13)*2);
    SHAPE(t,cloth('r'),15,-66,23,-63,28,-65-wave,35,-68-wave,32,-63,35,-63,28,-61,22,-60,15,-63);
    line(t,cloth('v'),20,-63,26,-63);
    if(strike){
        SHAPE(t,cloth('V'),-15,-72,-3,-72,2,-71,-7,-70);
        rect(t,cloth('A'),-12,-72,10,1);
        line(t,cloth('G'),-5,-51,3,-49);
    }
}
static void catfish(Ink g,int pose,int frame){
    /* 潮呑みの主 — Giant river catfish spirit with bronze bell-scales and whiskers */
    int bob=(int)(sin(frame*.11)*2.5);
    int lunge=pose==2&&frame>=8&&frame<23;
    Ink t=place(g,lunge?-8:0,bob,1);
    /* Swirling teal mist underbelly */
    for(int i=0;i<5;i++){
        int mx=-34+i*16+(int)(sin(frame*.14+i)*3), my=-8+(i%2)*3;
        oval(t,cloth('n'),mx-10,my-5,20,10);
        oval(t,cloth('T'),mx-7,my-3,14,6);
    }
    /* Tail fin curving up at right */
    int wag=(int)(sin(frame*.16)*5);
    SHAPE(t,cloth('#'),16,-24,32,-32,46,-46+wag,52,-36+wag,44,-22+wag,50,-10+wag,36,-12,18,-14);
    SHAPE(t,cloth('t'),18,-22,32,-29,44,-41+wag,47,-34+wag,40,-22+wag,44,-13+wag,34,-14,20,-16);
    line(t,cloth('U'),24,-25,42,-36+wag); line(t,cloth('U'),26,-19,40,-16+wag);
    /* Heavy dark-teal fish body */
    SHAPE(t,cloth('#'),-42,-28,-32,-42,-8,-48,18,-42,30,-28,26,-14,8,-8,-22,-8,-40,-16);
    SHAPE(t,cloth('H'),-39,-27,-30,-39,-8,-45,16,-39,26,-27,23,-16,8,-11,-20,-11,-37,-17);
    SHAPE(t,cloth('J'),-34,-26,-24,-36,-6,-41,14,-35,20,-26,10,-20,-18,-20,-32,-22);
    /* Dorsal bronze bell-plates */
    for(int i=0;i<4;i++){
        int bx=-18+i*11, by=-45+i*2;
        SHAPE(t,cloth('#'),bx-4,by+4,bx,by-5,bx+5,by+4);
        SHAPE(t,cloth('G'),bx-2,by+3,bx,by-3,bx+3,by+3);
        rect(t,cloth('A'),bx,by-1,2,2);
    }
    /* Glowing amber eye & wide jaw */
    oval(t,cloth('#'),-32,-34,10,9); oval(t,cloth('r'),-30,-32,7,6);
    oval(t,cloth('A'),-29,-31,4,4); rect(t,cloth('w'),-28,-31,2,2);
    if(lunge){
        SHAPE(t,cloth('#'),-48,-24,-32,-24,-30,-10,-46,-12);
        SHAPE(t,cloth('r'),-46,-22,-33,-22,-32,-12,-44,-14);
        for(int i=0;i<4;i++) rect(t,cloth('a'),-44+i*3,-22,2,3);
    } else {
        line(t,cloth('#'),-41,-20,-24,-18);
        line(t,cloth('G'),-40,-19,-26,-17);
    }
    /* Long golden barbels (whiskers) */
    int w1=(int)(sin(frame*.18)*4), w2=(int)(cos(frame*.15)*4);
    stroke(t,cloth('#'),-38,-22,-54,-28+w1,3); stroke(t,cloth('G'),-38,-22,-54,-28+w1,1);
    stroke(t,cloth('#'),-36,-17,-52,-10+w2,3); stroke(t,cloth('A'),-36,-17,-52,-10+w2,1);
}
static void ironcrab(Ink g,int pose,int frame){
    /* 鎖巻きの鉄衛 — Armored sluice-gate crab/guardian wrapped in bronze chains */
    int step=(int)(sin(frame*.13)*2);
    int slam=pose==2&&frame>=8&&frame<23;
    Ink t=place(g,slam?-6:0,step,1);
    /* Six armored legs */
    for(int i=0;i<3;i++){
        int lx=-20+i*16, lift=(i%2)?step:-step;
        stroke(t,cloth('#'),lx,-20,lx-12,-8+lift,6); stroke(t,cloth('i'),lx,-20,lx-12,-8+lift,3);
        stroke(t,cloth('#'),lx+12,-20,lx+24,-6-lift,6); stroke(t,cloth('i'),lx+12,-20,lx+24,-6-lift,3);
    }
    /* Main dome carapace */
    SHAPE(t,cloth('#'),-30,-30,-24,-50,-6,-58,12,-58,28,-48,32,-28,22,-16,-22,-16);
    SHAPE(t,cloth('H'),-27,-30,-21,-48,-5,-55,11,-55,25,-46,28,-29,20,-19,-20,-19);
    SHAPE(t,cloth('i'),-22,-36,-16,-48,-2,-52,12,-50,20,-42,14,-32,-14,-32);
    /* Bronze chains criss-crossing shell */
    stroke(t,cloth('g'),-24,-34,24,-44,4); stroke(t,cloth('A'),-24,-35,24,-45,1);
    stroke(t,cloth('g'),-20,-46,22,-26,4); stroke(t,cloth('A'),-20,-47,22,-27,1);
    /* Glowing red sluice-visor */
    rect(t,cloth('#'),-18,-36,24,8); rect(t,cloth('r'),-16,-35,20,6);
    rect(t,cloth('V'),-12,-34,12,4); rect(t,cloth('A'),-8,-33,4,2);
    /* Massive left crushing claw */
    int cx=slam?-46:-36, cy=slam?-22:-30;
    SHAPE(t,cloth('#'),-24,-28,cx+8,cy-10,cx-10,cy-14,cx-16,cy-2,cx-6,cy+4,cx-14,cy+10,cx,cy+14,cx+12,cy+4,-18,-20);
    SHAPE(t,cloth('i'),-22,-27,cx+6,cy-8,cx-8,cy-11,cx-12,cy-2,cx-2,cy+3,cx-10,cy+8,cx,cy+11,cx+10,cy+3,-18,-22);
    line(t,cloth('G'),cx-8,cy-9,cx+4,cy-6); rect(t,cloth('A'),cx-6,cy-4,3,3);
}
static void wisp(Ink g,int pose,int frame){
    /* 鐘守の鎖霊 — Floating bronze hand-bell wrapped in ghostly teal flame */
    int floatY=(int)(sin(frame*.14)*6)-14;
    int flare=pose==2&&frame>=7&&frame<22;
    Ink t=place(g,flare?-6:0,floatY,1);
    /* Ghostly teal fire aura */
    for(int i=0;i<5;i++){
        int fx=-12+i*6, fh=14+(int)(sin(frame*.25+i*1.3)*6)+(flare?8:0);
        SHAPE(t,cloth('t'),fx-5,-36,fx,-36-fh,fx+5,-36);
        SHAPE(t,cloth('U'),fx-3,-36,fx,-36-fh*2/3,fx+3,-36);
    }
    /* Hanging chains */
    for(int s=-1;s<=1;s+=2){
        int sway=(int)(sin(frame*.17+s)*3);
        stroke(t,cloth('#'),s*10,-22,s*14+sway,-2,4);
        stroke(t,cloth('g'),s*10,-22,s*14+sway,-2,2);
    }
    /* Cracked bronze bell body */
    SHAPE(t,cloth('#'),-14,-44,-8,-52,8,-52,14,-44,18,-24,22,-18,-22,-18,-18,-24);
    SHAPE(t,cloth('e'),-12,-43,-6,-49,6,-49,12,-43,15,-25,18,-20,-18,-20,-15,-25);
    SHAPE(t,cloth('G'),-10,-42,-4,-47,2,-47,-4,-36,-10,-22,-15,-21,-12,-27);
    /* Glowing spirit eye inside crack */
    oval(t,cloth('#'),-6,-38,12,10);
    oval(t,cloth(flare?'V':'T'),-4,-36,8,6);
    rect(t,cloth('w'),-1,-34,3,3);
    /* Clapper */
    oval(t,cloth('G'),-4,-20,8,8);
}
static void villager(Ink g,int pose,int frame){
    /* 町人・渡し守 — Friendly hooded ferryman / townsfolk holding a warm lantern */
    int bob=(int)(sin(frame*.08)*1.2);
    Ink t=place(g,0,bob,1);
    /* Boots & cloak */
    rect(t,cloth('#'),-8,-10,7,10); rect(t,cloth('#'),2,-10,7,10);
    SHAPE(t,cloth('#'),-14,-10,-12,-42,-6,-48,6,-48,12,-42,14,-10);
    SHAPE(t,cloth('H'),-12,-12,-10,-40,-5,-46,5,-46,10,-40,12,-12);
    SHAPE(t,cloth('J'),-10,-38,-4,-44,4,-44,8,-38,6,-20,-8,-20);
    /* Sash */
    rect(t,cloth('g'),-11,-24,22,4);
    /* Head & straw/cloth hood */
    oval(t,cloth('#'),-9,-62,18,17); oval(t,cloth('f'),-7,-59,14,13);
    SHAPE(t,cloth('#'),-13,-55,-8,-66,8,-66,13,-55,8,-57,-8,-57);
    SHAPE(t,cloth('e'),-11,-56,-6,-64,6,-64,11,-56,6,-58,-6,-58);
    rect(t,cloth('#'),-4,-54,2,2); rect(t,cloth('#'),2,-54,2,2);
    /* Warm hanging hand-lantern */
    stroke(t,cloth('e'),10,-34,18,-36,3);
    rect(t,cloth('#'),15,-34,8,11); rect(t,cloth('G'),16,-33,6,9);
    rect(t,cloth('w'),18,-31,2,5);
    (void)pose;
}
static HDC spriteDC;
static void pixelActor(int id,int x,int y,int scale,int pose,int frame){
    /* Anchoring by the feet keeps all animations aligned to combat markers. */
    enum { W=168,H=114,AX=83,AY=104 };
    if(!spriteDC){
        spriteDC=CreateCompatibleDC(canvas);
        if(!spriteDC)return;
        HBITMAP surface=CreateCompatibleBitmap(canvas,W,H);
        if(!surface){DeleteDC(spriteDC);spriteDC=NULL;return;}
        SelectObject(spriteDC,surface);
    }
    Ink local={spriteDC,AX,AY,1,scale<0};Ink surface={spriteDC,0,0,1,0};
    rect(surface,0xff00dd,0,0,W,H);
    if(id<2)pixelHuman(local,id,pose,frame);
    else if(id==8)wolf(local,pose,frame);
    else if(id==9)kestrel(local,pose,frame);
    else if(id==10)diver(local,pose,frame);
    else if(id==11)catfish(local,pose,frame);
    else if(id==12)ironcrab(local,pose,frame);
    else if(id==13)wisp(local,pose,frame);
    else villager(local,pose,frame);
    if(pose==3){
        line(local,cloth('A'),-13,-43,4,-43);line(local,cloth('w'),-4,-49,-4,-38);
        rect(local,cloth('A'),-13,-48,2,2);rect(local,cloth('A'),7,-39,2,2);
    }
    double factor=fabs(scale*.0148);
    int dw=(int)lround(W*factor),dh=(int)lround(H*factor);
    if(dw>0&&dh>0)TransparentBlt(canvas,x-(int)lround(AX*factor),y-(int)lround(AY*factor),dw,dh,spriteDC,0,0,W,H,RGB(255,0,221));
}
