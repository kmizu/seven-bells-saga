/* Short synthesized acoustic cues. A separate waveOut stream lets the score
   continue through a hit. Buffers stay valid until the driver returns them. */
#include <windows.h>
#include <mmsystem.h>
#include <math.h>
#include <stdint.h>

#define RATE 22050
#define SAMPLES 14000
static HWAVEOUT device;
typedef struct { WAVEHDR header; int16_t data[SAMPLES]; } Voice;
static Voice pool[6];
static const double tau=6.283185307179586;

void game_cue(int cue) {
    if(cue<1 || cue>9) return;
    if(!device){
        WAVEFORMATEX fmt={WAVE_FORMAT_PCM,1,RATE,RATE*2,2,16,0};
        if(waveOutOpen(&device,WAVE_MAPPER,&fmt,0,0,CALLBACK_NULL)!=MMSYSERR_NOERROR)return;
    }
    Voice *v=NULL;
    for(int i=0;i<6;i++){
        WAVEHDR *h=&pool[i].header;
        if(h->dwFlags&WHDR_INQUEUE) continue;
        if(h->dwFlags&WHDR_PREPARED) waveOutUnprepareHeader(device,h,sizeof(*h));
        v=&pool[i]; break;
    }
    if(!v)return;
    int n=cue==5?12800:cue==3?11500:cue==8?12000:cue==7?9600:cue==6?1350:cue==9?3800:4800;
    uint32_t seed=0x1234ab + (uint32_t)cue*7919u;
    for(int i=0;i<n;i++){
        double t=(double)i/RATE, s=0;
        seed=seed*1664525u+1013904223u;
        double noise=((seed>>12)/524288.0-1);
        if(cue==1) /* Heavy Hammer Impact */
            s=.54*sin(tau*(72*t+5*(1-exp(-18*t))))*exp(-16*t)+noise*.26*exp(-46*t);
        else if(cue==2) /* Sharp Blade / Spear Slash */
            s=.36*noise*exp(-21*t)+.28*sin(tau*(1560*t-2300*t*t))*exp(-30*t);
        else if(cue==3){ /* Hirameki Lightbulb Spark (ピコーン！) */
            double f1 = t < 0.085 ? 1046.5 : 1567.98;
            double f2 = t < 0.085 ? 1318.5 : 2093.0;
            double u = t < 0.085 ? t : t - 0.085;
            s=.34*(sin(tau*f1*u)+.6*sin(tau*f2*u)+.3*sin(tau*f2*1.5*u))*exp(-7.5*u);
        }
        else if(cue==4) /* Enemy Hit */
            s=(.45*sin(tau*59*t)+.35*noise)*exp(-14*t);
        else if(cue==5){ /* Victory Fanfare */
            static const double notes[]={440,554.37,659.25,880};
            int k=(int)(t/.09);if(k>3)k=3;
            double u=t-k*.09;
            s=.38*(sin(tau*notes[k]*u)+.3*sin(2*tau*notes[k]*u))*exp(-11*u);
        }
        else if(cue==6) /* Menu click */
            s=.28*sin(tau*680*t)*exp(-52*t);
        else if(cue==7){ /* Water / Healing Magic Chime */
            static const double notes[]={523.25,659.25,783.99,1046.5};
            int k=(int)(t/.065);if(k>3)k=3;
            double u=t-k*.065;
            s=.32*(sin(tau*notes[k]*u)+.35*sin(tau*notes[k]*2*u))*exp(-10*u);
        }
        else if(cue==8){ /* Renkei Combo Chain Resonant Bell + Rising Chord */
            double bell=sin(tau*220*t)+.45*sin(tau*440*t)+.3*sin(tau*659.25*t)+.25*sin(tau*880*t);
            s=.32*bell*exp(-5.5*t) + .18*sin(tau*(523.25+600*t)*t)*exp(-12*t);
        }
        else { /* Guard Deflect / Break Metallic Clink */
            s=(.35*sin(tau*1180*t)+.25*sin(tau*1790*t)+.15*noise)*exp(-24*t);
        }
        double edge=fmin(1,fmin(i/35.,(n-1-i)/120.));
        v->data[i]=(int16_t)(s*edge*17500);
    }
    ZeroMemory(&v->header,sizeof(v->header));
    v->header.lpData=(LPSTR)v->data;v->header.dwBufferLength=n*2;
    if(waveOutPrepareHeader(device,&v->header,sizeof(v->header))==MMSYSERR_NOERROR)
        waveOutWrite(device,&v->header,sizeof(v->header));
}
