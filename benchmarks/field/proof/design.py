"""Two workers per paper, reverse the execution order on the second pass."""

import random
from recovery_suite import ROUTES
from .questions import TASKS

BATCHES = range(107, 117)


def schedule():
    names = list(TASKS)
    random.Random(1005427).shuffle(names)
    assert len(names) == len(ROUTES) + 1
    waves = {}
    for b in BATCHES:
        rep, offset = divmod(b - 107, 5)
        jobs = []
        for i in range(2 * offset, 2 * offset + 2):
            name = names[i]
            pair = ROUTES[i] if i < len(ROUTES) else ROUTES[2]
            for j, key in enumerate(pair):
                arms = ["isolated", "cli", "claude"]
                shift = (2 * i + j) % 3
                arms = arms[shift:] + arms[:shift]
                if (i + j) % 2:
                    arms = arms[::-1]
                if rep:
                    arms = arms[::-1]
                jobs.append(
                    dict(batch=b, name=name, unit=TASKS[name][0], key=key, arms=arms)
                )
        waves[b] = jobs
    assert len([j for jobs in waves.values() for j in jobs]) == 40
    assert all(
        j["arms"] == z["arms"][::-1]
        for b in list(BATCHES)[:5]
        for j, z in zip(waves[b], waves[b + 5])
    )
    assert all(
        sorted(j["arms"]) == ["claude", "cli", "isolated"]
        for jobs in waves.values()
        for j in jobs
    )
    return waves
