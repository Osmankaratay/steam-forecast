"""Evaluate the report's rounded point forecasts without refitting."""
import csv, math
from pathlib import Path

rows = list(csv.DictReader(Path(__file__).with_name('monthly.csv').open()))
assert len(rows)==143
for i,r in enumerate(rows):
    assert r['month']==f'{2015+i//12}-{i%12+1:02}'
y = [int(r['actual']) for r in rows]
pred = [float(r['reported_ets']) for r in rows[-5:]]
def metrics(values):
    errors = [a-b for a,b in zip(y[-5:],values)]
    return dict(MAPE=100*sum(abs(e)/a for e,a in zip(errors,y[-5:]))/5,
                RMSE=math.sqrt(sum(e**2 for e in errors)/5),bias=sum(errors)/5)
for label,v in [('ETS',pred),('Seasonal naive',y[-17:-12]),('Last observation',[y[-6]]*5)]:
    print(label,{k:round(x,3) for k,x in metrics(v).items()})
assert all(a>b for a,b in zip(y[-5:],pred))
