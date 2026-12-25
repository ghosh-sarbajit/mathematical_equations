"""Make complex_tree.mp4: the tree animation with a carol on 3 instruments.

The music is the verse of "We Wish You a Merry Christmas" (a traditional
English carol, public domain): "We wish you a Merry Christmas" three times
and "and a happy New Year". It plays 3 times at 111 beats per minute
(13 s each), each time on a different instrument, all synthesized here:
  1. music box: bell-like tines (a few partials, some slightly inharmonic,
     each fading at its own rate);
  2. piano: hammered strings (slightly stretched overtones, a fast then slow
     decay, dampers when a note ends), with a left-hand accompaniment;
  3. violin: bowed tone (bright overtones shaped by a body resonance, soft
     attack, vibrato), over a held cello bass and soft string chords.
The accompaniment is a waltz: the chord's root on beat 1 and a two-note
chord on beats 2 and 3. Each verse is mixed to the same loudness, and a
little echo adds room sound. The last note rings out to the end.

Video: the frames from complex_tree.py --frames-dir, 1 s per N value
(N = 0..40, 41 s), the same timing as complex_tree.gif.

Needs ffmpeg with libx264 and aac. Set FFMPEG=/path/to/ffmpeg if it is not
on PATH. Run from this folder: python make_video.py
Writes complex_tree.mp4.
"""

import os
import shutil
import subprocess
import sys
import tempfile

import numpy as np
from scipy.io import wavfile

SR = 44100
TOTAL_S = 41.0
FRAME_S, HOLD_S, N_FRAMES = 1.0, 1.0, 41         # must match complex_tree.py
BEAT = 0.54                                     # seconds (111 bpm, 3/4 time)
INSTRUMENTS = ["music box", "piano", "violin"]   # one verse each, in order

# --- The carol, in G major: (note, beats); None is a rest ----------------
# The verse is 24 beats: a 1-beat pickup, 7 full bars and a 2-beat last bar.
# When it repeats, the next pickup fills the 3rd beat of that last bar.
# (The chorus is kept for reference; only the verse is played.)
VERSE = [
    ("D4", 1),
    ("G4", 1), ("G4", .5), ("A4", .5), ("G4", .5), ("F#4", .5),
    ("E4", 1), ("E4", 1), ("E4", 1),
    ("A4", 1), ("A4", .5), ("B4", .5), ("A4", .5), ("G4", .5),
    ("F#4", 1), ("D4", 1), ("D4", 1),
    ("B4", 1), ("B4", .5), ("C5", .5), ("B4", .5), ("A4", .5),
    ("G4", 1), ("E4", 1), ("D4", .5), ("D4", .5),
    ("E4", 1), ("A4", 1), ("F#4", 1),
    ("G4", 2),
]
CHORUS = [
    ("D4", 1),
    ("G4", 1), ("G4", 1), ("G4", 1),
    ("F#4", 2), ("F#4", 1),
    ("G4", 1), ("F#4", 1), ("E4", 1),
    ("D4", 2), ("A4", 1),
    ("B4", 1), ("A4", 1), ("G4", 1),
    ("D5", 1), ("D4", 1), ("D4", .5), ("D4", .5),
    ("E4", 1), ("A4", 1), ("F#4", 1),
    ("G4", 2),
]
MELODY = VERSE

# One chord per bar: (root, minor?). Bars start after each pickup.
VERSE_CHORDS = [("G3", 0), ("C4", 0), ("A3", 0), ("D4", 0),
                ("B3", 0), ("E3", 1), ("C4", 0), ("G3", 0)]
CHORUS_CHORDS = [("G3", 0), ("D4", 0), ("E3", 1), ("D4", 0),
                 ("G3", 0), ("B3", 0), ("C4", 0), ("G3", 0)]

NAMES = {"C": 0, "D": 2, "E": 4, "F": 5, "G": 7, "A": 9, "B": 11}


def midi(name):
    """'F#4' -> 66."""
    pitch, octave = name[:-1], int(name[-1])
    return 12 * (octave + 1) + NAMES[pitch[0]] + pitch.count("#")


def freq(m):
    return 440.0 * 2 ** ((m - 69) / 12)


def tine(f, amp, dur=None, length=3.0):
    """Music box: a struck metal tine (rings on; dur is ignored)."""
    t = np.arange(int(length * SR)) / SR
    # partials (ratio to f, amplitude, decay time); higher notes fade faster
    shorten = (440.0 / f) ** 0.35
    partials = [(1.0, 1.00, 1.5), (2.0, 0.30, 0.8), (3.0, 0.10, 0.45),
                (4.16, 0.22, 0.28), (5.43, 0.07, 0.18)]
    sig = np.zeros_like(t)
    for ratio, a, tau in partials:
        if f * ratio < SR / 2:
            sig += a * np.sin(2 * np.pi * f * ratio * t) * np.exp(-t / (tau * shorten))
    attack = np.minimum(t / 0.002, 1.0)          # 2 ms strike
    return amp * sig * attack


def piano(f, amp, dur):
    """Piano: a hammered string, damped when the key is released."""
    length = dur + 0.6
    t = np.arange(int(length * SR)) / SR
    B = 0.0004                                   # string stiffness
    low = (261.6 / f)                            # low notes ring longer
    sig = np.zeros_like(t)
    for n in range(1, 11):
        fn = f * n * np.sqrt(1 + B * n * n)
        if fn >= SR / 2:
            break
        fast = np.exp(-t / (0.30 * low ** 0.3 / n ** 0.5))
        slow = np.exp(-t / (2.8 * low ** 0.5 / n ** 0.7))
        sig += n ** -1.3 * np.sin(2 * np.pi * fn * t) * (0.55 * fast + 0.45 * slow)
    attack = np.minimum(t / 0.003, 1.0)
    damper = np.where(t < dur, 1.0, np.exp(-(t - dur) / 0.12))
    return amp * sig * attack * damper


def violin(f, amp, dur):
    """Violin (or cello, lower down): a bowed string with vibrato."""
    length = dur + 0.25
    t = np.arange(int(length * SR)) / SR
    # vibrato: +-0.5 % at 5.5 Hz, fading in after the note starts
    depth = 0.005 * np.clip((t - 0.12) / 0.25, 0, 1)
    inst_f = f * (1 + depth * np.sin(2 * np.pi * 5.5 * t))
    phase = 2 * np.pi * np.cumsum(inst_f) / SR
    sig = np.zeros_like(t)
    for n in range(1, 15):
        fn = n * f
        if fn >= SR / 2:
            break
        body = (1 + 0.8 * np.exp(-((fn - 450) / 150) ** 2)
                + 1.2 * np.exp(-((fn - 3000) / 700) ** 2)) * np.exp(-fn / 6000)
        sig += body / n * np.sin(n * phase)
    rng = np.random.default_rng(int(f))
    sig += 0.02 * rng.standard_normal(len(t))    # a little bow noise
    attack = np.clip(t / 0.07, 0, 1)
    swell = 1 + 0.08 * np.sin(np.pi * np.clip(t / max(dur, 1e-3), 0, 1))
    release = np.where(t < dur, 1.0, np.exp(-(t - dur) / 0.08))
    return amp * sig * attack * swell * release / 2.5


def add(buf, start_s, note):
    i = int(start_s * SR)
    j = min(len(buf), i + len(note))
    if i < len(buf):
        buf[i:j] += note[:j - i]


def verse(buf, t0, instrument, final=False):
    """Add one verse (melody + accompaniment) starting at t0 seconds.

    In the final verse the last note and chord are held to the end of the
    video (under the fade-out), so bowed notes do not stop early.
    """
    end_s = TOTAL_S - 0.1
    lead = {"music box": tine, "piano": piano, "violin": violin}[instrument]

    # melody, one octave up
    t = t0
    for i, (name, beats) in enumerate(MELODY):
        dur = 0.92 * beats * BEAT
        if final and i == len(MELODY) - 1:
            dur = end_s - t
        if name:
            add(buf, t, lead(freq(midi(name) + 12), 0.55, dur))
        t += beats * BEAT

    # waltz accompaniment; bars start after the 1-beat pickup
    for b, (root, minor) in enumerate(VERSE_CHORDS):
        bar_t = t0 + (1 + 3 * b) * BEAT
        r = midi(root)
        third, fifth = r + (3 if minor else 4) + 12, r + 7 + 12
        last_bar = b == len(VERSE_CHORDS) - 1
        bar_beats = 2 if last_bar else 3
        hold = end_s - bar_t if (final and last_bar) else bar_beats * BEAT
        if instrument == "violin":
            # cello holds the root an octave down; soft strings hold the chord
            add(buf, bar_t, violin(freq(r - 12), 0.45, hold))
            for m in (third, fifth):
                add(buf, bar_t + BEAT, violin(freq(m), 0.12, hold - BEAT))
        else:
            add(buf, bar_t, lead(freq(r), 0.40, BEAT))
            for k in range(1, bar_beats):
                for m in (third, fifth):
                    add(buf, bar_t + k * BEAT, lead(freq(m), 0.14, 0.8 * BEAT))


def music():
    n = int(TOTAL_S * SR)
    verse_s = sum(b for _, b in MELODY) * BEAT
    mix = np.zeros(n)
    for i, instrument in enumerate(INSTRUMENTS):
        part = np.zeros(n)
        t0 = i * verse_s
        verse(part, t0, instrument, final=(i == len(INSTRUMENTS) - 1))
        # same loudness for every instrument, measured over its own verse
        a, b = int(t0 * SR), int(min(n, (t0 + verse_s) * SR))
        mix += part * 0.1 / np.sqrt(np.mean(part[a:b] ** 2))

    # a little room: three short echoes, slightly different left and right
    def echo(x, delays_ms, gains):
        y = x.copy()
        for d, g in zip(delays_ms, gains):
            k = int(SR * d / 1000)
            y[k:] += g * x[:-k]
        return y

    left = echo(mix, [113, 237, 389], [0.28, 0.16, 0.08])
    right = echo(mix, [131, 261, 421], [0.28, 0.16, 0.08])
    stereo = np.stack([left, right], axis=1)

    # fade in the first 50 ms and out over the last 2 s
    env = np.ones(n)
    env[:int(0.05 * SR)] = np.linspace(0, 1, int(0.05 * SR))
    env[-int(2 * SR):] = np.linspace(1, 0, int(2 * SR))
    stereo *= env[:, None]
    stereo *= 0.89 / np.max(np.abs(stereo))       # peak at about -1 dBFS
    return (stereo * 32767).astype(np.int16)


def main():
    ffmpeg = os.environ.get("FFMPEG") or shutil.which("ffmpeg")
    if not ffmpeg:
        sys.exit("ffmpeg not found: install it or set FFMPEG=/path/to/ffmpeg")
    here = os.path.dirname(os.path.abspath(__file__))

    with tempfile.TemporaryDirectory() as tmp:
        frames = os.path.join(tmp, "frames")
        subprocess.run([sys.executable, os.path.join(here, "complex_tree.py"),
                        "--frames-dir", frames], check=True, cwd=here)

        wav = os.path.join(tmp, "carol.wav")
        wavfile.write(wav, SR, music())
        print(f"wrote {TOTAL_S:.0f} s of music")

        # ffmpeg concat list: how long each frame stays on screen
        listing = os.path.join(tmp, "frames.txt")
        with open(listing, "w") as fh:
            for i in range(N_FRAMES):
                fh.write(f"file 'frames/frame_{i:03d}.png'\n")
                fh.write(f"duration {HOLD_S if i == N_FRAMES - 1 else FRAME_S}\n")
            fh.write(f"file 'frames/frame_{N_FRAMES - 1:03d}.png'\n")

        out = os.path.join(here, "complex_tree.mp4")
        subprocess.run([
            ffmpeg, "-y", "-loglevel", "error",
            "-f", "concat", "-safe", "0", "-i", listing,
            "-i", wav,
            "-vf", "fps=25,pad=ceil(iw/2)*2:ceil(ih/2)*2,format=yuv420p",
            "-c:v", "libx264", "-crf", "18", "-tune", "stillimage",
            "-c:a", "aac", "-b:a", "192k",
            "-t", str(TOTAL_S), "-movflags", "+faststart", out,
        ], check=True)
        print(f"wrote {out}")


if __name__ == "__main__":
    main()
