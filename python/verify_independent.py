"""Independent reconstruction from raw responses and frozen FY2025 reference inputs.
No R scores or endpoints are used to construct Python scores/outcomes. R output
labels are used only to identify the item definitions being compared. Participant
records and detailed outputs remain local. NumPy and pandas are required.
"""
from pathlib import Path
import os, math, re, unicodedata, json, warnings, platform
import numpy as np
import pandas as pd
BASE=Path(__file__).resolve().parents[1]
OUT=BASE/'outputs/validation'
LEVELS=['High income','Upper middle income','Lower middle income','Low income']
GI=['General Gastroenterologist','IBD physician (has received training specific to IBD)']
warnings.filterwarnings('ignore',category=RuntimeWarning)
def betacf(a,b,x):
    tiny=1e-300
    qab=a+b; qap=a+1; qam=a-1
    c=1.; d=1-qab*x/qap
    if abs(d)<tiny: d=tiny
    d=1/d; h=d
    for m in range(1,10001):
        m2=2*m
        aa=m*(b-m)*x/((qam+m2)*(a+m2))
        d=1+aa*d
        if abs(d)<tiny:d=tiny
        c=1+aa/c
        if abs(c)<tiny:c=tiny
        d=1/d;h*=d*c
        aa=-(a+m)*(qab+m)*x/((a+m2)*(qap+m2))
        d=1+aa*d
        if abs(d)<tiny:d=tiny
        c=1+aa/c
        if abs(c)<tiny:c=tiny
        d=1/d;delta=d*c;h*=delta
        if abs(delta-1)<3e-15:return h
    raise RuntimeError('Incomplete beta failed to converge')


def ibeta(a,b,x):
    if x<=0:return 0.
    if x>=1:return 1.
    bt=math.exp(math.lgamma(a+b)-math.lgamma(a)-math.lgamma(b)+a*math.log(x)+b*math.log1p(-x))
    if x<(a+1)/(a+b+2):return bt*betacf(a,b,x)/a
    return 1-bt*betacf(b,a,1-x)/b


def t_twosided(t,df):
    return ibeta(df/2,.5,df/(df+t*t))


def t975(df):
    lo=0.;hi=1.
    while t_twosided(hi,df)>.05:hi*=2
    for _ in range(90):
        mid=(lo+hi)/2
        if t_twosided(mid,df)>.05:lo=mid
        else:hi=mid
    return (lo+hi)/2


assert abs(t975(1)-12.7062047361747)<1e-10
assert abs(t975(2)-4.30265272969614)<1e-10
assert abs(t975(10)-2.22813885196494)<1e-10


def component(y,cluster):
    y=np.asarray(y,dtype=float);cluster=np.asarray(cluster)
    yes=np.isfinite(y);y=y[yes];cluster=cluster[yes]
    names,inv=np.unique(cluster,return_inverse=True)
    n=len(y);g=len(names)
    W=np.eye(g)[inv]  # direct respondent-by-country membership, independent route
    sizes=W.sum(axis=0);mean=y.mean()
    if g<2:return dict(n=n,g=g,mean=mean,v=np.nan,tr=np.nan,ss=np.nan)
    norm=np.sqrt(1-sizes/n)
    adjusted_sums=(W.T@(y-mean))/(norm*n)
    # Coefficient influence vectors after residualising country membership.
    P=(W-sizes[None,:]/n)/(norm[None,:]*n)
    K=P.T@P
    return dict(n=n,g=g,mean=mean,v=float(adjusted_sums@adjusted_sums),tr=float(np.trace(K)),ss=float(np.sum(K*K)))


def diff(a,b,scale=1):
    est=(a['mean']-b['mean'])*scale
    se=math.sqrt(a['v']+b['v'])*scale
    den=a['ss']+b['ss']
    df=(a['tr']+b['tr'])**2/den if np.isfinite(den) and den>0 else np.nan
    if not np.isfinite(se) or not np.isfinite(df) or se<=0:
        return dict(estimate=est,se=se,df=df,ci_low=np.nan,ci_high=np.nan,p=np.nan)
    crit=t975(df)
    return dict(estimate=est,se=se,df=df,ci_low=est-crit*se,ci_high=est+crit*se,p=t_twosided(abs(est/se),df))


def value(s,q,corrected):
    if pd.isna(s):return np.nan
    s=str(s).lower().strip()
    if q=='q10':return {'very uncomfortable':0,'uncomfortable':0,'neutral':1,'comfortable':2,'very comfortable':2}.get(s,np.nan)
    if q in ('q12','q17'):
        for prefix,sc in [('no access',0),('limited access',2/3 if corrected else 1),('moderate access',4/3 if corrected else 1),('full access',2)]:
            if s.startswith(prefix):return sc
    if q=='q14':return {'less than 1 month':2,'1-6 months':2,'7-12 months':1,'1-2 years':0,'more than 2 years':0,'not sure':np.nan if corrected else 0}.get(s,np.nan)
    if q=='q22':
        for prefixes,sc in [(('nearly impossible','very difficult','difficult'),0),(('neutral',),1),(('very easy','easy'),2),(('not relevant',),np.nan if corrected else 1)]:
            if s.startswith(prefixes):return sc
    if q=='q26':
        for prefix,sc in [('not available',0),('limited availability',1),('readily available',2)]:
            if s.startswith(prefix):return sc
    if q=='q31':
        for prefixes,sc in [(('not addressed','poorly addressed'),0),(('moderately addressed',),1),(('well addressed','fully addressed'),2)]:
            if s.startswith(prefixes):return sc
    if q=='q33':return {'not applicable':0,'partially applicable':1,'mostly applicable':2}.get(s,np.nan)
    if q=='q37':return {'yes':2,'no':0 if corrected else 1,'not sure':np.nan if corrected else 1}.get(s,np.nan)
    if q=='q38':
        for prefixes,sc in [(('no impact','minimal impact'),2),(('moderate impact',),1),(('significant impact','very significant impact'),0)]:
            if s.startswith(prefixes):return sc
    return np.nan


def norm(s):
    if pd.isna(s): return ''
    s=unicodedata.normalize('NFKD',str(s)).encode('ascii','ignore').decode().lower().strip()
    return ' '.join(re.sub('[^a-z ]','',s).split())

def prepare():
    path=Path(os.environ.get('IBD_RAW_CSV',BASE/'data_private/raw_survey.csv'))
    raw=pd.read_csv(path,header=None,dtype=str,keep_default_na=False)
    codes=[x.lower() or 'source_id' for x in raw.iloc[0]]
    d=raw.iloc[3:].copy();d.columns=codes;d=d.replace('',np.nan);d['analysis_id']=np.arange(1,len(d)+1)
    consent=d.qid65.eq('I have read and understood the terms above and agree to participate in the survey.')
    initial=consent & d.q2.notna() & d.q2.str.strip().ne('')
    d['country_raw']=d.q3.fillna(d.q53)
    mapping=pd.read_csv(BASE/'reference/country_mapping.csv').set_index('COUNTRY_NAME',drop=False)
    lookup={norm(r.COUNTRY_NAME):r.COUNTRY_NAME for _,r in mapping.iterrows()}
    d['mapped_country']=d.country_raw.map(norm).map(lookup)
    d['resolved_iso3']=d.mapped_country.map(mapping.COUNTRY_CODE).replace({'KSV':'XKX'})
    aliases={'Hong Kong SAR':'HKG','Viet Nam':'VNM','South Korea':'KOR','United Kingdom of Great Britain and Northern Ireland':'GBR','Egypt':'EGY','Iran':'IRN','Turkey':'TUR','The former Yugoslav Republic of Macedonia':'MKD','United Republic of Tanzania':'TZA','Taiwan':'TWN','Democratic Republic of the Congo':'COD','Slovakia':'SVK','Libyan Arab Jamahiriya':'LBY'}
    d['resolved_iso3']=d.mapped_country.str.lower().map({k.lower():v for k,v in aliases.items()}).fillna(d.resolved_iso3)
    wb=pd.read_csv(BASE/'reference/worldbank_fy2025.csv').set_index('wb_code')
    d['income_fy2025']=d.resolved_iso3.map(wb.wb_FY25_code).map({'H':'High income','UM':'Upper middle income','LM':'Lower middle income','L':'Low income'})
    d=d.loc[initial & d.mapped_country.notna() & d.income_fy2025.notna()].reset_index(drop=True)
    d['q8']=d.q8.replace({'25-Jan':'1-25'})
    for v in ['q9_1','q9_2']:d[v]=d[v].replace({'25-Oct':'10-25'})
    assert len(d)==2663 and d.mapped_country.nunique()==101
    return d

def selections(s):
    if pd.isna(s):return []
    # Protect the questionnaire's single composite nurse/APP/PA option.
    s=str(s).replace('IBD nurse, IBD advanced practice provider, IBD physician assistant','__NURSE__')
    out=[];buf='';depth=0
    for ch in s:
        if ch=='(':depth+=1
        if ch==')':depth=max(depth-1,0)
        if ch==',' and depth==0:out.append(buf.strip());buf=''
        else:buf+=ch
    out.append(buf.strip())
    return list(dict.fromkeys(x.replace('__NURSE__','IBD nurse, IBD advanced practice provider, IBD physician assistant') for x in out if x))

def known_cohort(d):
    out=d.copy()
    for v in d.columns:
        if re.fullmatch(r'q\d+(?:_\d+)?',v):out.loc[out[v].str.strip().str.lower().eq('not sure'),v]=np.nan
    out.loc[out.q22.str.lower().str.startswith('not relevant',na=False),'q22']=np.nan
    for v in ['q18','q24','q25']:
        texts=[c for c in d if re.fullmatch(v+r'_\d+_text',c)]
        uncertain=np.zeros(len(d),dtype=bool)
        for t in texts:uncertain|=d[t].str.lower().str.contains('not sure',na=False).to_numpy()
        only=np.array([bool(x) and all(y.lower().startswith('other') for y in x) for x in d[v].map(selections)])
        out.loc[uncertain & only,v]=np.nan
    return out

audit=[]
def check(kind,label,a,b,tol=1e-8):
    aa=np.asarray(a,dtype=float);bb=np.asarray(b,dtype=float)
    same=aa.shape==bb.shape and np.array_equal(np.isfinite(aa),np.isfinite(bb))
    delta=float(np.max(np.abs(aa[np.isfinite(aa)]-bb[np.isfinite(bb)]))) if same and np.any(np.isfinite(aa)) else (0. if same else np.inf)
    audit.append(dict(kind=kind,id=label,values_compared=aa.size,max_absolute_difference=delta,passed=bool(same and delta<tol)))

d=prepare();rco=pd.read_csv(BASE/'outputs/data/cohort.csv',low_memory=False)
check('cohort','analysis_ids',d.analysis_id,rco.analysis_id,1e-12)
assert d.mapped_country.tolist()==rco.mapped_country.tolist() and d.income_fy2025.tolist()==rco.income_fy2025.tolist()
sizes={'q10':5,'q12':9,'q14':4,'q17':20,'q22':1,'q26':5,'q31':10,'q33':7,'q37':12,'q38':8}
items={};dom={};old={}
for q,n in sizes.items():
    cols=[q] if q=='q22' else [f'{q}_{j}' for j in range(1,n+1)]
    for c in cols:items[c]=d[c].map(lambda s:value(s,q,True)).to_numpy();old[c]=d[c].map(lambda s:value(s,q,False)).to_numpy()
    dom[q]=np.nanmean(np.column_stack([items[c] for c in cols]),axis=1)
for j in [21,22,23]:old[f'q17_{j}']=d[f'q17_{j}'].map(lambda s:value(s,'q17',False)).to_numpy()
im=np.column_stack(list(items.values()));dm=np.column_stack(list(dom.values()))
main=np.nanmean(im,axis=1);equal=np.nanmean(dm,axis=1)
seven=equal.copy();seven[np.isfinite(dm).sum(axis=1)<7]=np.nan
half=main.copy();half[np.isfinite(im).sum(axis=1)<41]=np.nan
scores={'original_score':np.nanmean(np.column_stack(list(old.values())),axis=1),'main_score':main,'equal_domain_score':equal,'seven_domain_score':seven,'half_items_score':half}
rs=pd.read_csv(BASE/'outputs/data/scores.csv')
for k,x in scores.items():check('raw_score_reconstruction',k,x,rs[k],1e-12)
check('coverage','valid_items',np.isfinite(im).sum(axis=1),rs.n_items,1e-12)
check('coverage','valid_domains',np.isfinite(dm).sum(axis=1),rs.n_domains,1e-12)
cutoff=np.nanmedian(main);rdef=pd.read_csv(BASE/'outputs/tables/median_definition.csv')
check('median','cutoff',[cutoff],[rdef.median_cutoff.iloc[0]],1e-12)
summary=pd.read_csv(BASE/'outputs/tables/score_summary_by_income.csv')
for _,r in summary.iterrows():
    mask=np.ones(len(d),bool) if r.income=='Overall' else d.income_fy2025.eq(r.income).to_numpy()
    y=scores[r.scenario][mask];y=y[np.isfinite(y)]
    vals=[len(y),np.mean(y),np.std(y,ddof=1),np.median(y),np.quantile(y,.25),np.quantile(y,.75),np.min(y),np.max(y)]
    check('score_summary',r.scenario+' / '+r.income,vals,[r[k] for k in ['n','mean','sd','median','q1','q3','min','max']])

def verify_contrasts(y,income,country,rows,scale,kind,label):
    comp={g:component(y[income.eq(g)],country[income.eq(g)]) for g in LEVELS}
    for g in LEVELS[1:]:
        py=diff(comp[g],comp[LEVELS[0]],scale);r=rows.loc[rows.income.eq(g)].iloc[0]
        check(kind,label+' / '+g,[py[k] for k in ['estimate','se','df','ci_low','ci_high','p']],[r[k] for k in ['estimate','se','df','ci_low','ci_high','p']],1e-7)
        check('country_support',label+' / '+g,[comp[g]['n'],comp[g]['g'],comp[LEVELS[0]]['n'],comp[LEVELS[0]]['g']],[r.n_group,r.countries_group,r.n_reference,r.countries_reference],1e-12)

sr=pd.read_csv(BASE/'outputs/tables/score_CR2_contrasts.csv')
for co in ['full_cohort','GI_IBD_physicians']:
    mask=np.ones(len(d),bool) if co=='full_cohort' else d.q4.isin(GI).to_numpy()
    for sc in list(scores)[1:]:verify_contrasts(scores[sc][mask],d.loc[mask,'income_fy2025'].reset_index(drop=True),d.loc[mask,'mapped_country'].reset_index(drop=True),sr.loc[sr.cohort.eq(co)&sr.scenario.eq(sc)],1,'score_CR2',co+' / '+sc)

desc=known_cohort(d)
br=pd.read_csv(BASE/'outputs/tables/binary_CR2_contrasts.csv')
r_endpoints=pd.read_csv(BASE/'outputs/data/descriptive_binary_endpoints.csv',low_memory=False)
defs=r_endpoints[['variable','item']].drop_duplicates()
endpoint_values={}
for _,de in defs.iterrows():
    v=de.variable;rawvar=v.split('__')[0];suffix=v.split('__')[1];x=desc[rawvar];known=x.notna().to_numpy();low=x.str.lower().fillna('')
    if suffix.startswith('selection_'):
        target=' '.join(de['item'].casefold().split())
        choices=x.map(selections);y=np.array([any(' '.join(t.casefold().split())==target for t in a) for a in choices],float);known=choices.map(len).gt(0).to_numpy()
    elif suffix in ['full','full_or_moderate']:
        known=low.str.match(r'^(no|limited|moderate|full) access').to_numpy();y=low.str.match('^full access' if suffix=='full' else r'^(full|moderate) access').to_numpy(float)
    elif suffix=='comfortable':y=low.isin(['comfortable','very comfortable']).to_numpy(float)
    elif suffix=='over6m':y=low.isin(['7-12 months','1-2 years','more than 2 years']).to_numpy(float)
    elif suffix=='significant':y=low.str.match('^(significant impact|very significant impact)').to_numpy(float)
    elif suffix=='laparoscopic':y=low.str.contains('both|,|laparoscopic|minimally',regex=True).to_numpy(float)
    elif suffix=='rank1':
        xx=pd.to_numeric(x,errors='coerce');prefix=rawvar.split('_')[0];n=sum(bool(re.fullmatch(prefix+r'_\d+',c)) for c in d)
        known=(xx.notna()&xx.ge(1)&xx.le(n)&xx.eq(xx.round())).to_numpy();y=xx.eq(1).to_numpy(float)
    elif suffix=='yes':known=low.isin(['yes','no']).to_numpy();y=low.eq('yes').to_numpy(float)
    else:raise ValueError(v)
    y[~known]=np.nan;endpoint_values[v]=y
    rendpoint=r_endpoints.loc[r_endpoints.variable.eq(v)].set_index('analysis_id').loc[d.analysis_id,'outcome']
    check('raw_endpoint_reconstruction',v,y,rendpoint.to_numpy(),1e-12)
    if v.startswith('q37_'):continue  # Policy rows are descriptive, without added hypothesis tests.
    for co in ['full_cohort','GI_IBD_physicians']:
        mask=np.ones(len(d),bool) if co=='full_cohort' else d.q4.isin(GI).to_numpy()
        verify_contrasts(y[mask],d.loc[mask,'income_fy2025'].reset_index(drop=True),d.loc[mask,'mapped_country'].reset_index(drop=True),br.loc[br.cohort.eq(co)&br.variable.eq(v)],100,'binary_CR2',co+' / '+v)

def alpha(x):
    x=x[np.isfinite(x).all(axis=1)];k=x.shape[1]
    a=k/(k-1)*(1-np.var(x,axis=0,ddof=1).sum()/np.var(x.sum(axis=1),ddof=1)) if k>1 and len(x)>1 else np.nan
    return len(x),k,a
ra=pd.read_csv(BASE/'outputs/tables/internal_consistency.csv')
for label,x in [('81 final items',im),('10 available-item domain means',dm)]:
    r=ra.loc[ra.scale.eq(label)].iloc[0];check('internal_consistency',label,alpha(x),[r.n_complete,r['items'],r.alpha])
dd=pd.read_csv(BASE/'outputs/tables/domain_definitions.csv')
for _,definition in dd.iterrows():
    q=definition.domain;label=definition.domain_name
    columns=[k for k in items if k==q or k.startswith(q+'_')]
    r=ra.loc[ra.scale.eq(label)].iloc[0]
    check('internal_consistency',label,alpha(np.column_stack([items[k] for k in columns])),[r.n_complete,r['items'],r.alpha])

# Validate the entire categorical count/denominator table directly from raw responses.
distributions=pd.read_csv(BASE/'outputs/tables/all_response_distributions.csv',dtype={'category':str})
for (v,g),rows in distributions.groupby(['variable','group'],sort=False):
    raw=desc.loc[desc.income_fy2025.eq(g),v]
    if rows.response_type.iloc[0]=='Multiselect':
        choices=raw.map(selections);den=int(choices.map(len).gt(0).sum())
        for _,r in rows.iterrows():
            target=' '.join(r['item'].casefold().split())
            yes=sum(any(' '.join(x.casefold().split())==target for x in ss) for ss in choices)
            count=yes if r.category=='Yes' else den-yes
            check('categorical_counts',v+' / '+g+' / '+r['item']+' / '+r.category,[count,den],[r.n,r.denominator],1e-12)
    else:
        vals=raw.fillna('').map(lambda x:' '.join(str(x).split()));den=int(vals.ne('').sum())
        for _,r in rows.iterrows():check('categorical_counts',v+' / '+g+' / '+str(r.category),[int(vals.eq(str(r.category)).sum()),den],[r.n,r.denominator],1e-12)

def bh_python(p):
    p=np.asarray(p,float);out=np.full(len(p),np.nan);ii=np.where(np.isfinite(p))[0]
    order=ii[np.argsort(p[ii])];m=len(order)
    if m:out[order]=np.minimum(1,np.minimum.accumulate((p[order]*m/np.arange(1,m+1))[::-1])[::-1])
    return out
for (co,fam),rr in br.groupby(['cohort','family'],sort=False):check('FDR',co+' / '+fam,bh_python(rr.p),rr.p_fdr_within_family)
for (co,sc),rr in sr.groupby(['cohort','scenario'],sort=False):check('FDR',co+' / '+sc,bh_python(rr.p),rr.p_fdr_within_specification)

# Policy reporting uses the raw responses, before known_cohort removes unknowns.
# Reconstruct both denominators independently; do not derive Python counts from
# the R summary table. These checks require run_all.R (tables and figures).
policy=pd.read_csv(BASE/'outputs/tables/policy_response_denominators.csv')
policy_variables=[f'q37_{j}' for j in range(1,13)]
policy_groups=LEVELS+['Overall']
expected_policy_keys={(v,g) for v in policy_variables for g in policy_groups}
policy_keys=list(zip(policy.variable,policy.income))
check('policy_reporting','complete 60-row item/income grid',
      [len(policy),len(set(policy_keys)),int(set(policy_keys)==expected_policy_keys)],
      [60,60,1],1e-12)
policy=policy.set_index(['variable','income'])
policy_expected={}
for v in policy_variables:
    for g in policy_groups:
        raw_values=d[v] if g=='Overall' else d.loc[d.income_fy2025.eq(g),v]
        responses=raw_values.fillna('').str.strip().str.upper()
        yes=int(responses.eq('YES').sum());no=int(responses.eq('NO').sum())
        unsure=int(responses.eq('NOT SURE').sum());blank=int(responses.eq('').sum())
        known=yes+no;answered=known+unsure;total=len(responses)
        expected=dict(cohort_n=total,answered_n=answered,blank_n=blank,known_n=known,
                      yes_n=yes,no_n=no,not_sure_n=unsure)
        policy_expected[(v,g)]=expected
        r=policy.loc[(v,g)]
        check('policy_reporting_counts',v+' / '+g,
              [expected[k] for k in expected]+[yes+no+unsure+blank],
              [r[k] for k in expected]+[total],1e-12)
        percentages=[100*yes/answered,100*no/answered,100*unsure/answered,
                     100*yes/known,100*no/known]
        check('policy_reporting_percentages',v+' / '+g,percentages,
              [r[k] for k in ['yes_pct_all_answered','no_pct_all_answered',
                             'not_sure_pct_all_answered','yes_pct_known','no_pct_known']],1e-9)

policy_figure=pd.read_csv(BASE/'outputs/figures/Supplementary_Figure_8_Policy_Availability_data.csv')
category_counts={'Yes':'yes_n','No':'no_n','Not sure':'not_sure_n'}
expected_figure_keys={(v,g,c) for v in policy_variables for g in LEVELS for c in category_counts}
figure_keys=list(zip(policy_figure.variable,policy_figure.group,policy_figure.category))
check('policy_figure','complete 144-row item/income/category grid',
      [len(policy_figure),len(set(figure_keys)),int(set(figure_keys)==expected_figure_keys)],
      [144,144,1],1e-12)
for _,r in policy_figure.iterrows():
    expected=policy_expected[(r.variable,r.group)]
    count=expected[category_counts[r.category]]
    label=r.variable+' / '+r.group+' / '+r.category
    check('policy_figure_counts',label,
          [count,expected['answered_n'],expected['known_n'],expected['blank_n'],0],
          [r.n,r.denominator,r.known_denominator,r.missing_n,r.invalid_n],1e-12)
    check('policy_figure_proportions',label,[count/expected['answered_n']],[r.pct],1e-12)

result=pd.DataFrame(audit);result.to_csv(OUT/'python_independent_validation.csv',index=False)
record={'checks':len(result),'passed':int(result.passed.sum()),'failed':int((~result.passed).sum()),'maximum_absolute_difference':float(result.max_absolute_difference.max()),'binary_endpoint_definitions_checked':len(defs),'inferential_binary_endpoints':int(br.variable.nunique()),'pairwise_binary_contrasts':len(br),'pairwise_score_contrasts':len(sr),'policy_reporting_rows_checked':len(policy),'policy_figure_rows_checked':len(policy_figure),'python':platform.python_version(),'numpy':np.__version__,'pandas':pd.__version__,'scope':'Independent raw cohort and FY2025 reconstruction; all 5 scores, coverage, summaries, 240 binary endpoint definitions (including 12 descriptive policy endpoints), full/GI CR2 pairwise estimates/SE/df/CI/p for 228 inferential endpoints, all categorical counts, FDR and all reported alpha calculations; 60 policy reporting rows with all-answered and known-response denominators, plus 144 three-category policy figure rows. Multivariate HTZ and demographic Pearson/Welch tests use their R implementations and are not independently recalculated in Python.'}
(OUT/'python_validation_summary.json').write_text(json.dumps(record,indent=2))
print(json.dumps(record,indent=2))
if not result.passed.all():
    print(result.loc[~result.passed].to_string(index=False));raise SystemExit(1)

