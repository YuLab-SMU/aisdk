"""Sixth literature cohort: five named WorkBuddy Flash routes paired once each."""
from itertools import combinations
import random

MODELS = {name: name for name in ("deepseek-v4.1-flash", "glm-5.3-flash", "hy4.1-flash",
                                  "kimi-k3.2-flash", "minimax-m3.1-flash")}
BATCHES = range(127, 137)


def schedule():
    from .questions import TASKS
    names = list(TASKS)
    pairs = list(combinations(MODELS, 2))
    random.Random(839107).shuffle(names)
    assert len(names) == len(pairs)
    waves = {}
    for b in BATCHES:
        rep, offset = divmod(b - min(BATCHES), 5)
        jobs = []
        for i in (2 * offset, 2 * offset + 1):
            name = names[i]
            for j, key in enumerate(pairs[i]):
                arms = ["isolated", "cli", "claude"]
                shift = (2 * i + j) % 3
                arms = arms[shift:] + arms[:shift]
                if (i + j + rep) % 2:
                    arms.reverse()
                jobs.append(dict(batch=b, name=name, unit=TASKS[name][0], key=key, arms=arms))
        waves[b] = jobs
    return waves
