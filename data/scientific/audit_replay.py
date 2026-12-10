import pandas as pd,numpy as np, zipfile, hashlib, argparse
from scipy.stats import rankdata
from scipy.special import logit,expit
from scipy.optimize import minimize
from pathlib import Path
parser=argparse.ArgumentParser(); parser.add_argument('original_archive',type=Path); parser.add_argument('replay_archive',type=Path); parser.add_argument('pilot_bundle',type=Path); parser.add_argument('output_directory',type=Path); args=parser.parse_args(); a=args.original_archive; b=args.replay_archive; out=args.output_directory; out.mkdir(parents=True,exist_ok=True)
z=zipfile.ZipFile(b); orig=zipfile.ZipFile(a)
rd=lambda z,n: pd.read_csv(z.open(n),keep_default_na=False,na_values=[''])
p=rd(z,'predictions.csv'); d=rd(z,'directions.csv'); s=rd(z,'replay_status.csv'); o=rd(orig,'pilot_results.csv'); c=rd(z,'replay_cohorts.csv'); keys=['scenario','replicate','seed','task','method']
print('integrity',z.testzip(),len(z.namelist()),len(p),len(d),len(s)); print('hash',hashlib.md5(a.read_bytes()).hexdigest(),z.read('provenance.txt').decode().splitlines()[-3:]); print('source hash',hashlib.md5(zipfile.ZipFile(args.pilot_bundle).read('WP13A_pilot.R')).hexdigest());print('same cohort/inventory',z.read('replay_cohorts.csv')==orig.read('cohort_audit.csv'),z.read('package_inventory.csv')==orig.read('package_inventory.csv'))
print('dups',p.duplicated(keys+['partition','row_id']).sum(),d.duplicated(keys+['variable']).sum(),s.duplicated(keys).sum()); print('partition sizes',p.groupby(keys+['partition']).size().value_counts()); print('directions sizes',d.groupby(keys).size().value_counts()); print('outcomes invariance',p.groupby(['scenario','replicate','task','partition','row_id'])[['observed','event','true_index']].nunique().max()); print('status match',s.fillna('').equals(o[s.columns].fillna('')))
def concord(t,e,lp):
 # earlier event versus later observed time, half credit for tied risk
 valid=(t[:,None]<t[None,:]) & (e[:,None]==1)
 # same time event/censor comparable (no ties in data expected)
 valid|=(t[:,None]==t[None,:]) & (e[:,None]==1)&(e[None,:]==0)
 delta=lp[:,None]-lp[None,:]
 return ((delta>0)[valid].sum()+.5*(delta==0)[valid].sum())/valid.sum()
rows=[]
for k,g in p.groupby(keys+['partition'],sort=False):
 y=g.observed.to_numpy(); pred=g.prediction.to_numpy(); score=g.score.to_numpy(); eta=g.true_index.to_numpy(); row=dict(zip(keys+['partition'],k)); task=k[3]; row['score_truth_abs_cor']=abs(np.corrcoef(score,eta)[0,1]) if np.std(score)>0 else np.nan
 if task=='regression':row.update(rmse=np.sqrt(np.mean((y-pred)**2)),mae=np.mean(abs(y-pred)),pred_sd=np.std(pred,ddof=1),r2=1-np.sum((y-pred)**2)/np.sum((y-y.mean())**2))
 elif task=='binary':
  q=np.clip(pred,1e-15,1-1e-15); lp=logit(q); n1=y.sum(); n0=len(y)-n1
  row.update(auc=(rankdata(pred)[y==1].sum()-n1*(n1+1)/2)/(n1*n0),brier=np.mean((y-pred)**2),log_loss=-np.mean(y*np.log(q)+(1-y)*np.log1p(-q)),extreme=np.mean((pred<.1)|(pred>.9)),pred_sd=np.std(pred,ddof=1),mean_prob=pred.mean(),prevalence=y.mean())
  if np.std(lp)>1e-10:
   X=np.column_stack([np.ones(len(y)),lp]); fit=minimize(lambda v:np.sum(np.logaddexp(0,X@v)-y*(X@v)),[0,1],jac=lambda v:X.T@(expit(X@v)-y),method='BFGS',tol=1e-9); row.update(cal_intercept=fit.x[0],cal_slope=fit.x[1],cal_grad=np.max(abs(fit.jac)))
 else:row.update(c_index=concord(y,g.event.to_numpy(),pred),pred_sd=np.std(pred,ddof=1))
 rows.append(row)
m=pd.DataFrame(rows)
bs=[]
for k,g in d.groupby(keys,sort=False):
 v=g.direction_standardised.to_numpy()/g.training_scale.to_numpy(); t=g.true_direction.to_numpy(); active=t!=0; nz=abs(v)>1e-10*np.max(abs(v)); cos=abs(v@t)/(np.linalg.norm(v)*np.linalg.norm(t)) if np.linalg.norm(v)>0 else np.nan
 dist=np.sqrt(max(0,1-min(1,cos)**2)) if np.isfinite(cos) else np.nan
 top=np.argsort(-abs(v),kind='stable')[:3]; bs.append(dict(zip(keys,k),subspace_distance=dist,top3_hits=active[top].sum() if np.linalg.norm(v)>0 else np.nan,actual_support=nz.sum(),true_hits=(nz&active).sum(),active_energy=np.sum(v[active]**2)/np.sum(v**2) if np.linalg.norm(v)>0 else np.nan))
bases=pd.DataFrame(bs)
recon=m[m.partition=='test'].merge(bases,on=keys).merge(o,on=keys,suffixes=('_replay','_original'))
for col in ['rmse','mae','auc','brier','log_loss','c_index','subspace_distance']:
 a1=recon[col+'_replay']; a2=recon[col+'_original']; err=abs(a1-a2); print('metric',col,'n',err.count(),'max',err.max(),'bad1e-7',(err>1e-7).sum(),'missing mismatch',(a1.isna()!=a2.isna()).sum())
print('TRAIN TEST MEANS'); print(m.groupby(['scenario','task','method','partition'])[['rmse','auc','brier','log_loss','c_index','pred_sd','extreme','cal_slope','score_truth_abs_cor']].mean().round(4).to_string()); print('basis means',bases.groupby(['scenario','task','method'])[['top3_hits','active_energy','actual_support','true_hits']].mean().round(4).to_string()); print('sparse exact',bases[bases.method=='ssurv_sparse_mec'].to_string(index=False));print('cal maxgrad',m.cal_grad.max())
m.to_csv(out/'partition_metrics.csv',index=False); bases.to_csv(out/'direction_metrics.csv',index=False); recon.to_csv(out/'original_reconciliation.csv',index=False)
