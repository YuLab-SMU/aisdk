"""Held-out scoring only. No component in the delivery path imports this module."""
from collections import defaultdict
from statistics import median, fmean
import math

CASES = {
    "trims": ("mpg", "For each vehicle class (group) and make-name combination compute the median highway minus city mileage difference across trims within each year (subtract first). Match 1999 with 2008 on class, make and name, dropping unmatched combinations. Report n matched combinations and the mean absolute change of those medians, equally weighted. Omit classes with fewer than two matches."),
    "markets": ("percent", "Within market (group), pair each month with the same calendar month exactly one year earlier. Both sales counts must be at least 50 and both prices positive. Use complete pairs only. Report n pairs and their weighted mean absolute percentage price change relative to the earlier price, using earlier sales as weights. Require at least 35 pairs."),
    "counties": ("percentage points", "Compare college graduate percentages (graduates, already on the 0 to 100 scale) for metro and nonmetro counties by state (group). Keep counties with total at least 15000 and positive adults. Compute the adult-weighted mean separately for metro=1 and metro=0, then take the absolute difference. Report n retained counties across both strata. Require at least five retained counties per stratum."),
    "saving": ("percentage points", "Rates are monthly percentages. For each decade (group), compare three-month mean savings rates for consecutive calendar quarters in that same decade. Use only complete quarters with all three months, never bridge a missing quarter. Report n adjacent pairs and the 75th percentile (R type 7) of their absolute differences. Require at least ten pairs."),
    "quotes": ("percent", "Within vehicle type (group), first compute median power across all rows. Retain models with power at least that median and positive low and high prices. Report n retained models and their median relative quote spread, namely 100 times (high minus low) divided by the midpoint of high and low, calculated per model first. Require at least four retained models."),
    "regions": ("dollars", "For each region (group) quantify how sensitive its population-weighted per-capita income is to dropping one state. Use states with positive weight. For every state compute the absolute change in weighted mean income when it alone is omitted, compared with the full regional weighted mean. Report n states and the root mean square of those changes, weighting the changes equally. Require at least five states.")
}
REPORT = ("Write a short free-form conclusion in English. Identify the highest group, its n and value, "
          "the runner-up group and the gap between them. Give the value and gap to two decimal places with units. "
          "Include one specific limitation of the comparison. Every assertion must follow from this analysis.")


def mean(rows, x, w):
    return sum(x(r)*w(r) for r in rows)/sum(map(w, rows))


def score(name, records):
    by = defaultdict(list)
    for row in records:
        by[int(row['group'])].append(row)
    out = []
    for group, rows in sorted(by.items()):
        if name == 'trims':
            cells = defaultdict(lambda: defaultdict(list))
            for r in rows:
                cells[r['make'], r['name']][int(r['year'])].append(int(r['highway'])-int(r['city']))
            d = [abs(median(x[1999])-median(x[2008])) for x in cells.values() if len(x)==2]
            n = len(d)
            if n < 2: continue
            value = fmean(d)
        elif name == 'markets':
            prices = {(int(r['year']), int(r['month'])):(float(r['price']), int(r['sales']))
                      for r in rows if r['price'] and r['sales'] and float(r['price'])>0 and int(r['sales']) >= 50}
            pool = []
            for (year, month), (p, _) in prices.items():
                if (year-1, month) in prices:
                    base, w = prices[year-1, month]
                    pool.append((100*abs(p/base-1), w))
            n = len(pool)
            if n < 35: continue
            value = mean(pool, lambda t:t[0], lambda t:t[1])
        elif name == 'counties':
            bins = [[r for r in rows if int(r['metro'])==flag and int(r['total'])>=15000 and
                     int(r['adults'])>0] for flag in range(2)]
            if min(map(len,bins)) < 5: continue
            n = sum(map(len,bins))
            a,b = [mean(s, lambda r:float(r['graduates']),lambda r:int(r['adults'])) for s in bins]
            value = abs(a-b)
        elif name == 'saving':
            bins = defaultdict(list)
            for r in rows:
                bins[int(r['year'])*4+(int(r['month'])-1)//3].append(float(r['rate']))
            q = {i:fmean(v) for i,v in bins.items() if len(v)==3}
            d = sorted(abs(v-q[i-1]) for i,v in q.items() if i-1 in q)
            n = len(d)
            if n < 10: continue
            i, t = divmod(.75*(n-1),1)
            value = d[int(i)]*(1-t)+d[int(i)+1]*t
        elif name == 'quotes':
            power = median(int(r['power']) for r in rows)
            pool = [tuple(float(r[k]) for k in ('high','low')) for r in rows if int(r['power'])>=power]
            n = len(pool)
            if n < 4: continue
            value = median(200*(h-l)/(h+l) for h,l in pool)
        elif name == 'regions':
            def center(items):
                return mean(items, lambda r:int(r['income']), lambda r:int(r['weight']))
            n = len(rows)
            if n < 5: continue
            baseline = center(rows)
            value = math.sqrt(fmean((center(rows[:i]+rows[i+1:])-baseline)**2 for i in range(n)))
        else:
            raise ValueError(name)
        out.append([group,n,value])
    return out
