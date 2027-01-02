"""Make the sounds of the game: python3 assets/make-sounds.py

Everything is calculated, so there are no recordings of others in the game. They are
mono, 16 bits. What they are for is in sounds.lisp.
"""
import os
import wave
import numpy as np

RATE = 32000
HERE = os.path.dirname(os.path.abspath(__file__))


def seconds(length):
    """Return the times of all samples of LENGTH seconds."""
    return np.arange(int(length * RATE)) / RATE


def write(name, samples, peak=0.8):
    """Write SAMPLES to the file NAME, so that the loudest one is PEAK."""
    fade = int(0.01 * RATE)
    samples[-fade:] *= np.linspace(1, 0, fade)
    samples = samples / np.abs(samples).max() * peak
    with wave.open(os.path.join(HERE, name), "wb") as out:
        out.setnchannels(1)
        out.setsampwidth(2)
        out.setframerate(RATE)
        out.writeframes((samples * 32767).astype("<i2").tobytes())


def bell(length, pitch):
    """Return the sound of a small glass bell."""
    t = seconds(length)
    # (factor of the pitch, loudness, how fast it gets quiet)
    partials = [(1, 1.0, 5), (2.0, 0.35, 8), (2.76, 0.25, 11), (5.4, 0.12, 18)]
    sound = sum(loud * np.exp(-fast * t) * np.sin(2 * np.pi * pitch * factor * t)
                for factor, loud, fast in partials)
    return sound * np.minimum(1, t / 0.003)


def bling():
    """Two bells, a fourth apart."""
    sound = np.zeros(int(0.9 * RATE))
    for start, pitch in [(0.0, 1174.7), (0.09, 1568.0)]:
        first = int(start * RATE)
        sound[first:] += bell(0.9, pitch)[:len(sound) - first]
    return sound


def horn_tone(length, pitch):
    """Return a tone of a big horn: it starts softly and a bit too low, then it gets brighter."""
    t = seconds(length)
    loud = np.minimum(1, t / 0.12) ** 1.5 * np.minimum(1, (length - t) / 0.18)
    wobble = 1 + 0.006 * np.sin(2 * np.pi * 5.2 * t) * np.minimum(1, t / 0.5)
    exact = pitch * (1 - 0.06 * np.exp(-t / 0.05)) * wobble
    phase = 2 * np.pi * np.cumsum(exact) / RATE
    sound = np.zeros(len(t))
    for number in range(1, 16):
        # the louder, the more overtones
        sound += np.sin(number * phase) * loud ** (1 + 0.25 * number) / number ** 1.15
    return sound


def horn():
    """A short and a long call over a valley: f.e. 'To arms!'"""
    parts = [(0.0, 0.42, 146.8), (0.46, 1.5, 220.0)]
    dry = np.zeros(int(2.9 * RATE))
    for start, length, pitch in parts:
        # two horns, never exactly the same
        for detune, shift in [(1, 0.0), (1.006, 0.018)]:
            tone = horn_tone(length, pitch * detune)
            first = int((start + shift) * RATE)
            dry[first:first + len(tone)] += tone
    # the echo of the hills
    wet = dry.copy()
    for delay, loud in [(0.11, 0.3), (0.19, 0.22), (0.31, 0.16), (0.47, 0.1), (0.66, 0.06)]:
        shift = int(delay * RATE)
        wet[shift:] += loud * dry[:-shift]
    return np.tanh(0.5 * wet)


if __name__ == "__main__":
    write("bling.wav", bling(), 0.6)
    write("horn.wav", horn())
