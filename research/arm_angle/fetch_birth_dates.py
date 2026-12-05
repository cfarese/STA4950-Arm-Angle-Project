"""Cache public MLB birth dates and name aliases; no currentAge is used.

Run from repository root with network access. The committed CSVs let the R
experiment run offline. Source URLs and retrieval date are preserved.
"""
import csv
import datetime
import json
from pathlib import Path
import urllib.request

root = Path('research/arm_angle/data')
root.mkdir(parents=True, exist_ok=True)
people = {}
sources = []
for year in (2023, 2024, 2025):
    url = f'https://statsapi.mlb.com/api/v1/sports/1/players?season={year}'
    # Reuse the original downloaded response if available.
    cached = Path(f'/tmp/sta4950_players{year}.json')
    raw = cached.read_bytes() if cached.exists() else urllib.request.urlopen(url, timeout=30).read()
    for person in json.loads(raw)['people']:
        people[person['id']] = person
    sources.append(url)
with (root / 'mlb_birth_dates.csv').open('w') as f:
    w = csv.writer(f)
    w.writerow(['mlbam_id', 'full_name', 'birth_date'])
    for p in sorted(people.values(), key=lambda p: p['id']):
        w.writerow([p['id'], p['fullName'], p.get('birthDate', '')])
with (root / 'mlb_name_aliases.csv').open('w') as f:
    w = csv.writer(f)
    w.writerow(['mlbam_id', 'alias', 'birth_date'])
    for p in sorted(people.values(), key=lambda p: p['id']):
        names = {p.get(k, '') for k in ('fullName','fullFMLName','firstLastName','nameFirstLast')}
        for first in ('firstName', 'useName'):
            names.add(p.get(first, '') + ' ' + p.get('lastName', ''))
        for name in sorted(names - {''}):
            w.writerow([p['id'], name, p.get('birthDate', '')])
(root / 'provenance.json').write_text(json.dumps({
    'retrieved_utc': datetime.datetime.now(datetime.timezone.utc).isoformat(),
    'sources': sources,
    'fields': 'Historical age calculated from birthDate and July 1 of the season; currentAge ignored.',
}, indent=2) + '\n')
