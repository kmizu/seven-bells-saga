"""Render the four original scores for 灰鐘の渡し. Requires NumPy and SciPy.

All timings are expressed in quarter notes. Events, releases and delay taps
wrap around the bar line, so each WAV is one continuous loop.
"""
from pathlib import Path
import math
import wave

import numpy as np
from scipy.signal import butter, sosfilt

RATE = 32000
TAU = 2 * np.pi
OUT = Path(__file__).resolve().parents[1] / "assets"


class Score:
    def __init__(self, bpm, bars, seed):
        self.beat = 60 / bpm
        self.bars = bars
        self.rng = np.random.default_rng(seed)
        self.mix = np.zeros((round(bars * 4 * self.beat * RATE), 2))
        self.room = np.zeros_like(self.mix)

    def add(self, beat, mono, gain, pan, send=0.12):
        start = round(beat * self.beat * RATE) % len(self.mix)
        angle = (pan + 1) * np.pi / 4
        stereo = mono[:, None] * (gain * np.array([np.cos(angle), np.sin(angle)]))
        count = min(len(mono), len(self.mix) - start)
        for buf, level in ((self.mix, 1), (self.room, send)):
            buf[start:start + count] += level * stereo[:count]
            if count < len(mono):
                buf[:len(mono)-count] += level * stereo[count:]

    def note(self, timbre, at, midi, beats, gain, pan=0):
        freq = 440 * 2 ** ((midi - 69) / 12)
        gate = beats * self.beat
        attack, release, send = {
            "lead": (.011, .095, .32), "answer": (.034, .14, .29),
            "bass": (.003, .043, .025), "guitar": (.006, .045, .10),
            "strings": (.14, .24, .42), "bell": (.004, .95, .60),
            "lute": (.004, .19, .32), "reed": (.045, .17, .44),
        }[timbre]
        t = np.arange(round((gate + release) * RATE)) / RATE
        phase = TAU * freq * t
        env = np.minimum(t / attack, 1) * np.clip(1 - (t-gate) / release, 0, 1) ** 2
        if timbre in ("lead", "answer", "reed"):
            vibrato = .63 * (freq / 660) * np.sin(TAU * 5.5 * t) * np.minimum(t / .22, 1)
            phase += vibrato - .025 * TAU * freq * .018 * (1-np.exp(-t/.018))
            weights = {
                "lead": [1, .49, .39, .13, .19, .08, .08],
                "answer": [1, .32, .19, .08, .05],
                "reed": [1, .08, .29, .03, .09],
            }[timbre]
            y = sum(a * np.sin((n+1)*phase) for n, a in enumerate(weights))
            if timbre == "lead":
                y += .20 * np.sin(phase * 1.0034 + .5)
            y *= .81 + .19 * np.exp(-t / .13)
        elif timbre == "bass":
            y = np.sin(phase) + .48 * np.sin(2*phase) + .21 * np.sin(3*phase)
            y += .30 * np.sin(5*phase) * np.exp(-t/.041)
            y *= .67 + .33*np.exp(-t/.14)
        elif timbre == "guitar":
            # Picked root and fifth on the same mildly overdriven amp.
            pick = .65 + .35 * np.exp(-t/.065)
            def string(p):
                return np.sin(p) + .34*np.sin(2*p) + .20*np.sin(3*p) + .12*np.sin(5*p)
            y = np.tanh(1.25 * pick * (string(phase) + .70*string(phase*1.499)))
            y += .12 * np.sin(phase * 2.004)
            y *= .60 + .40*np.exp(-t/.09)
        elif timbre == "strings":
            y = np.zeros_like(t)
            for ratio in (.9974, 1.0027):
                p = phase*ratio + .12*np.sin(TAU*4.6*t)
                y += sum(np.sin(h*p)/h**1.22 for h in range(1,9)) * .5
        elif timbre == "bell":
            y = sum(a * np.sin(phase*r) * np.exp(-t/decay)
                    for r,a,decay in [(1,.68,1.1),(2,.53,.68),(2.72,.29,.45),
                                       (4.14,.19,.33),(5.46,.09,.22)])
        else:
            y = np.sin(phase)*np.exp(-t/.73)
            y += sum(np.sin(phase*h)*np.exp(-t/(.65/h))*.8/h for h in (2,3,4,5))
        self.add(at, y*env, gain, pan, send)

    def drum(self, name, at, gain, pan=0):
        duration = {"kick":.27, "snare":.23, "hat":.068, "open":.20,
                    "crash":.87, "tom":.32}[name]
        t = np.arange(round(duration*RATE)) / RATE
        noise = self.rng.uniform(-1,1,len(t))
        if name in ("kick","tom"):
            root, sweep = (49, 110) if name == "kick" else (109, 73)
            p = TAU*(root*t + sweep*.029*(1-np.exp(-t/.029)))
            y = np.sin(p)*np.exp(-t/(.061 if name == "kick" else .088))
            y += .27*noise*np.exp(-t/.012)
        elif name == "snare":
            n = sosfilt(butter(2, [1300, 10500], btype="bandpass", fs=RATE,output="sos"), noise)
            y = 1.4*n*np.exp(-t/.055) + np.sin(TAU*188*t)*np.exp(-t/.051)
            y += .25*np.sin(TAU*320*t)*np.exp(-t/.030)
        else:
            hp = sosfilt(butter(2, 6700, btype="high", fs=RATE, output="sos"),noise)
            metal = sum(np.sin(TAU*f*t + 1.4*np.sin(TAU*1371*t))
                        for f in (3711,5263,7129,8911)) * .10
            y = (hp + metal)*np.exp(-t/(duration*.24))
        y *= np.minimum(t/.0018,1)*np.clip((duration-t)/.013,0,1)
        self.add(at,y,gain,pan,.03 if name=="kick" else .22)

    def save(self, name):
        for delay, amp, swap in ((.057,.24,True),(.101,.19,False),(.153,.15,True),
                                 (.213,.10,False),(.296,.079,True),(.408,.05,False)):
            echo = self.room[:, ::-1] if swap else self.room
            self.mix += amp*np.roll(echo,round(delay*RATE),axis=0)
        mastered = np.tanh(self.mix * 1.12)
        mastered *= .88 / np.max(np.abs(mastered))
        pcm = np.rint(mastered*32767).astype("<i2")
        path = OUT / (name+".wav")
        with wave.open(str(path), "wb") as fh:
            fh.setparams((2,2,RATE,0,"NONE","not compressed"))
            fh.writeframes(pcm.tobytes())
        print(f"{name}: {len(pcm)/RATE:.3f}s, RMS {np.sqrt(np.mean(mastered**2)):.3f}, "
              f"boundary step {np.max(np.abs(mastered[-1]-mastered[0])):.5f}")


# D minor. Each melody bar lists (onset in quarter notes, MIDI pitch, gate).
# The opening D-A-C-E figure reappears in the boss's high-register answer.
THEME = [
    [(0,74,.68),(.75,81,.22),(1,84,.42),(1.5,88,.42),(2,86,1.37),(3.5,81,.43)],
    [(0,82,.72),(.75,81,.22),(1,79,.83),(2,77,.42),(2.5,79,.42),(3,81,.85)],
    [(0,79,.44),(.5,77,.44),(1,76,.88),(2,72,.68),(2.75,74,.22),(3,76,.90)],
    [(0,81,1.37),(1.5,80,.42),(2,81,.42),(2.5,83,.42),(3,85,.80)],
    [(0,86,.70),(.75,84,.23),(1,81,.92),(2,77,.44),(2.5,81,.44),(3,84,.9)],
    [(0,86,.88),(1,89,.88),(2,88,.68),(2.75,86,.23),(3,84,.88)],
    [(0,82,.87),(1,81,.43),(1.5,79,.43),(2,77,.86),(3,76,.86)],
    [(0,73,.68),(.75,76,.22),(1,81,1.37),(2.5,79,.42),(3,76,.42),(3.5,73,.42)],
]
COUNTER = [
    [(0,77,1.38),(1.5,81,.44),(2,88,.88),(3,86,.88)],
    [(0,84,1.86),(2,81,.42),(2.5,84,.42),(3,89,.87)],
    [(0,91,.90),(1,89,.43),(1.5,88,.43),(2,86,1.40),(3.5,84,.43)],
    [(0,85,1.86),(2,81,.86),(3,76,.43),(3.5,79,.43)],
    [(0,77,.72),(.75,81,.23),(1,86,.89),(2,89,1.4),(3.5,88,.43)],
    [(0,86,.65),(.75,89,.23),(1,93,.87),(2,91,.87),(3,89,.87)],
    [(0,88,.86),(1,84,.87),(2,82,.43),(2.5,81,.43),(3,79,.89)],
    [(0,81,1.41),(1.5,85,.42),(2,88,1.32),(3.5,85,.42)],
]
# (bass, close upper voicing)
HARM = [(38,(62,65,69)),(34,(62,65,70)),(36,(60,64,67)),(33,(61,64,69)),
        (38,(62,65,69)),(34,(65,69,74)),(31,(62,65,70)),(33,(61,64,67))]


def combat(boss):
    score = Score(178 if boss else 162, 24 if boss else 16, 213 if boss else 59)
    for bar in range(score.bars):
        i, at = bar % 8, 4*bar
        low, chord = HARM[i]
        finale = bar >= score.bars - 8
        # The boss's opening eight bars sit on a D pedal beneath changing harmony.
        pedal = 38 if boss and bar<8 and i not in (3,7) else low
        if boss:
            accents = (0,.5,.75,1.5,2,2.5,2.75,3.5)
        else:
            accents = (0,.5,1,1.5,2,2.5,3,3.5)
        for k,offset in enumerate(accents):
            interval = (0,0,7,12,0,7,12,7)[k]
            score.note("bass",at+offset,pedal+interval,.25 if boss else .39,.235)
        for offset in ((0,.75,1.5,2,2.75,3.5) if boss else (0,1.5,2.5,3.5)):
            length = .38 if offset%1==0 else .22
            score.note("guitar",at+offset,low+12,length,.088,-.65)
            score.note("guitar",at+offset+.019,low+12,length*.93,.079,.67)
        for k,note in enumerate(chord):
            score.note("strings",at+.017*k,note,3.76,.045,(-.64,.23,.65)[k])
        if boss and bar<8:
            # Bell tolls in half time while strings answer on the offbeat.
            for off,n in ((0,chord[0]+12),(2.75,chord[2]+12)):
                score.note("bell",at+off,n,1.13,.17,-.16)
            for off,n in zip((.5,1,1.5,2,2.5,3,3.5),chord+chord+chord[:1]):
                score.note("answer",at+off,n,.28,.12,.28)
        else:
            melody = COUNTER[i] if finale else THEME[i]
            for off,n,length in melody:
                score.note("lead",at+off,n,length,.184,-.13)
                if finale and (length>=.65 or off==0):
                    lower = max(p for c in chord for p in (c,c+12,c+24) if p<n-1)
                    score.note("answer",at+off+.026,lower,length*.92,.108,.34)
            if boss and i%2==0:
                score.note("bell",at,chord[2]+12,1.0,.13,.63)
        kicks = (0,.75,1.75,2,2.75,3.5) if boss else (0,1.5,2,3.5)
        for off in kicks:
            score.drum("kick",at+off,.53 if off%1==0 else .36)
        for off in (1,3):
            score.drum("snare",at+off,.36,.09)
        for k in range(8):
            score.drum("open" if k==7 and i%2==0 else "hat",at+k*.5,.15 if k%2 else .10,-.33)
        if i in (3,7):
            for k,off in enumerate((3.25,3.5,3.75)):
                score.drum("tom" if i==7 and k<2 else "snare",at+off,.18+.05*k,-.23+.21*k)
        if i in (0,4):
            score.drum("crash",at,.28,.55)
    score.save("boss" if boss else "battle")


def waterside(ending):
    score = Score(90 if ending else 84, 8, 19)
    major = [(38,(62,66,69)),(33,(61,64,69)),(35,(62,66,71)),(31,(62,67,71)),
             (38,(62,66,69)),(40,(64,67,71)),(33,(61,64,69)),(38,(62,66,69))]
    for i,(bass,chord) in enumerate(major if ending else HARM):
        at = 4*i
        for k,n in enumerate(chord):
            score.note("strings",at+.035*k,n,3.8,.062,(-.55,.05,.58)[k])
        score.note("bass",at,bass,2.6,.13)
        for k,j in enumerate((0,2,1,2,0,1,2,1)):
            if not ending and k in (2,6):
                continue
            score.note("lute",at+.5*k,chord[j]+(12 if k==3 else 0),.55,.14 if k%2==0 else .09,-.37+.09*k)
        melody = [
            [(0,74,1.4),(1.5,81,.45),(2,78 if ending else 77,1.7)],
            [(.5,76,.9),(1.5,73 if ending else 74,1.8)],
            [(0,74,.9),(1,78 if ending else 79,.9),(2,81,1.8)],
            [(0,79,1.4),(1.5,76,.47),(2,74 if ending else 73,1.7)],
            [(0,78 if ending else 77,1.4),(1.5,81,.45),(2,86,1.8)],
            [(0,83 if ending else 82,.94),(1,81,.94),(2,79,1.83)],
            [(0,76,1.55),(2,73 if ending else 77,1.7)],
            [(0,74 if ending else 76,2.7)],
        ][i]
        for off,n,length in melody:
            score.note("reed",at+off,n,length,.18 if ending else .135,.10)
        if i%2==0:
            score.note("bell",at,chord[0]+12,1.40,.13,-.18)
    score.save("ending" if ending else "field")


if __name__ == "__main__":
    OUT.mkdir(exist_ok=True)
    waterside(False)
    combat(False)
    combat(True)
    waterside(True)
