#!/usr/bin/env python3
"""Rebuild the full SPXW panel from the verified vendor archive."""
import argparse
import gzip
import hashlib
import io
import json
import os
from pathlib import Path
from tempfile import TemporaryDirectory
from zipfile import ZipFile

import numpy as np
import pandas as pd

from download_data import verified_archive

ROOT = Path(__file__).resolve().parents[2]
CSV_SHA256 = "5f6ad8a168875aea98018fb03087372e553c994d887a793a626529ecf505987e"
TENORS = np.array([1 / 12, .25, 1, 2, 5, 10, 30])

# Original quote selection, parity forward, spot correction and OTM filtering.
def clean_day(frame,rates):
    date=str(frame.quote_date.iloc[0])
    counts={'date':date,'all_rows':len(frame)}
    f=frame[(frame.contract.str[:-15]=='SPXW') & (frame['style']=='E') & (frame.settlement_time=='PM')].copy()
    counts['spxw_pm_rows']=len(f)
    f=f.rename(columns={'quote_date':'date','underlying_close':'S','strike':'K','iv':'vendor_iv'})
    f['vendor_S']=f['S']
    official=frame.loc[frame.underlying=='SPX','underlying_close'].dropna()
    if len(official): f['S']=float(official.median())
    f['spot_adjusted']=np.abs(f.S-f.vendor_S)>1e-9
    counts['spot_adjusted_rows']=int(f.spot_adjusted.sum())
    counts['spot_max_adjustment']=float(np.max(np.abs(f.S-f.vendor_S))) if len(f) else 0.
    f['T']=(pd.to_datetime(f.expiration)-pd.Timestamp(date)).dt.days/365
    f=f[(f['T']>=21/365)&(f['T']<=1)&(f['S']>0)&(f['K']>0)]
    counts['maturity_rows']=len(f)
    f=f[np.isfinite(f.bid)&np.isfinite(f.ask)&(f.bid>=.5)&(f.ask>=f.bid)].copy()
    f['mid']=(f.bid+f.ask)/2
    f['half_spread']=(f.ask-f.bid)/2
    f=f[((f.ask-f.bid)/f.mid<=.25)&((f.volume>=1)|(f.open_interest>=10))].copy()
    counts['quote_quality_rows']=len(f)
    f=f.drop_duplicates(['expiration','type','K'],keep=False)
    output=[]; expiry_rows=[]
    for expiry,g in f.groupby('expiration'):
        T=float(g['T'].iloc[0]); S=float(g.S.median())
        curve=np.array([np.nan if x is None else x for x in rates],dtype=float)/100
        ok=np.isfinite(curve)
        r=float(np.interp(T,TENORS[ok],curve[ok])); D=float(np.exp(-r*T))
        strike_ranks={k:i for i,k in enumerate(sorted(g.K.unique()))}
        g=g.copy();g['split']=np.where(g.K.map(strike_ranks)%2==0,'train','holdout')
        paired=g.pivot(index='K',columns='type',values=['mid','bid','ask','half_spread','split'])
        if not all(('mid',x) in paired.columns for x in ['call','put']):continue
        paired=paired.dropna(subset=[('mid','call'),('mid','put')])
        paired=paired[(paired.index/S>=.9)&(paired.index/S<=1.1)]
        train=paired[paired[('split','call')]=='train'].copy()
        if len(train)<4:continue
        implied=train.index.to_numpy()+(train[('mid','call')].astype(float)-train[('mid','put')].astype(float))/D
        center=float(np.median(implied));mad=float(np.median(np.abs(implied-center)))
        good=np.abs(implied-center)<=max(3*1.4826*mad,1.)
        F=float(np.median(implied[good]))
        if not .85<F/S<1.15:continue
        q=float(r-np.log(F/S)/T)
        lo=train.index.to_numpy()+(train[('bid','call')].astype(float)-train[('ask','put')].astype(float))/D
        hi=train.index.to_numpy()+(train[('ask','call')].astype(float)-train[('bid','put')].astype(float))/D
        interval_share=float(((lo<=F)&(F<=hi)).mean())
        g['r']=r;g['discount']=D;g['F']=F;g['q']=q
        g['log_moneyness']=np.log(g.K/F)
        g=g[(g.K/F>=.8)&(g.K/F<=1.2)&(((g.type=='put')&(g.K<F))|((g.type=='call')&(g.K>=F)))].copy()
        # A put transformed to a call by parity is used for some diagnostics;
        # fitting uses the original OTM price and its original spread.
        g['call_mid']=np.where(g.type=='call',g.mid,g.mid+D*(F-g.K))
        if len(g)<12:continue
        output.append(g)
        expiry_rows.append({'date':date,'expiration':expiry,'T':T,'S':S,'r':r,'discount':D,'F':F,'q':q,
            'parity_train_pairs':len(train),'parity_mad_points':mad,'parity_interval_share':interval_share,
            'usable_quotes':len(g),'train_quotes':int((g.split=='train').sum()),'holdout_quotes':int((g.split=='holdout').sum())})
    result=pd.concat(output,ignore_index=True) if output else pd.DataFrame()
    counts['otm_clean_rows']=len(result);counts['expiries']=len(expiry_rows)
    counts['S']=float(f.S.median()) if len(f) else None
    return result,counts,expiry_rows

def rebuild(archive_path, output):
    columns = [
        'date', 'expiration', 'contract', 'type', 'S', 'vendor_S', 'spot_adjusted',
        'K', 'T', 'bid', 'ask', 'mid', 'half_spread', 'r', 'discount', 'F', 'q',
        'log_moneyness', 'call_mid', 'volume', 'open_interest', 'split', 'vendor_iv'
    ]
    frames = []
    with ZipFile(archive_path) as archive:
        members = {Path(n).name: n for n in archive.namelist() if not n.endswith('/')}
        manifest = json.loads(archive.read(members['manifest.json']))
        for name in sorted(n for n in members if n.endswith('_options.csv')):
            with io.BytesIO(archive.read(members[name])) as stream:
                raw_day = pd.read_csv(stream, low_memory=False)
            clean, _, _ = clean_day(raw_day, manifest['rates'][name[:10]])
            if not clean.empty:
                frames.append(clean)
    panel = pd.concat(frames, ignore_index=True)[columns]
    panel = panel.sort_values(['date', 'expiration', 'K', 'type'])
    if (len(panel), panel['date'].nunique()) != (303205, 127):
        raise ValueError('Unexpected panel size or trading session count.')
    panel.to_csv(output, index=False)
    with gzip.open(output, 'rb') as stream:
        checksum = hashlib.file_digest(stream, 'sha256').hexdigest()
    if checksum != CSV_SHA256:
        raise ValueError(f'Rebuilt CSV checksum differs from the canonical panel: {checksum}')
    print(f'Verified {len(panel):,} rows across 127 sessions. CSV SHA-256 {checksum}.')


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--archive', type=Path, help='Local vendor ZIP (or set SPXW_RAW_ZIP).')
    parser.add_argument('--output', type=Path, default=ROOT/'data/processed/spxw_quotes.csv.gz',
                        help='Destination for the verified gzip CSV.')
    parser.add_argument('--replace', action='store_true', help='Replace an existing output.')
    args = parser.parse_args()
    output = args.output.expanduser().resolve()
    if not output.name.endswith('.csv.gz'):
        parser.error('--output must end in .csv.gz.')
    if output.exists() and not args.replace:
        parser.error('Output already exists. Use --replace to explicitly rebuild it.')
    output.parent.mkdir(parents=True, exist_ok=True)
    with TemporaryDirectory(prefix='rebuild-spxw-', dir=output.parent) as temp:
        stage = Path(temp)
        source = verified_archive(args.archive, stage)
        candidate = stage/'spxw_quotes.csv.gz'
        rebuild(source, candidate)
        if args.replace:
            os.replace(candidate, output)
        else:
            os.link(candidate, output)
    print(output)


if __name__ == '__main__':
    main()
