import type {ReviewDecision} from './QualityCentre'

// Stable, dataset-local finding identifiers. App.tsx clears accepted reviews on dataset edits.
const PREFIX='ssvrev2'
const enc=(value:string)=>encodeURIComponent(value)
const dec=(value:string)=>decodeURIComponent(value)
export type ReviewScope={kind:string;column:string;group:string;mode:'row'|'all';row:number;count:number}
export const rowReviewKey=(kind:string,column:string,group:string,row:number)=>
 `${PREFIX}|${enc(kind)}|${enc(column)}|${enc(group)}|row|${row}`
export const allReviewKey=(kind:string,column:string,group:string,count:number)=>
 `${PREFIX}|${enc(kind)}|${enc(column)}|${enc(group)}|all|${count}`
export function parseReviewKey(key:string):ReviewScope|null {
 const parts=key.split('|')
 if(parts.length!==6||parts[0]!==PREFIX||!['row','all'].includes(parts[4]))return null
 const n=Number(parts[5]);if(!Number.isSafeInteger(n)||n<0)return null
 try {return {kind:dec(parts[1]),column:dec(parts[2]),group:dec(parts[3]),mode:parts[4] as 'row'|'all',row:parts[4]==='row'?n:0,count:parts[4]==='all'?n:1}}catch{return null}
}
export function reviewedCount(decisions:ReviewDecision[],kind:string,column?:string,group?:string):number {
 const scopes=new Map<string,{all:number|null;rows:Set<number>}>()
 for(const decision of decisions){
  const r=parseReviewKey(decision.key)
  if(!r||r.kind!==kind||(column!==undefined&&r.column!==column)||(group!==undefined&&r.group!==group))continue
  const identity=`${r.column}\u0000${r.group}`
  const item=scopes.get(identity)??{all:null,rows:new Set<number>()}
  if(r.mode==='all') item.all=Math.max(item.all??0,r.count)
  else item.rows.add(r.row)
  scopes.set(identity,item)
 }
 return [...scopes.values()].reduce((sum,x)=>sum+(x.all??x.rows.size),0)
}
export function allReviewDecision(decisions:ReviewDecision[],kind:string,column:string,group:string):ReviewDecision|undefined {
 return decisions.find(a=>{const r=parseReviewKey(a.key);return r?.kind===kind&&r.column===column&&r.group===group&&r.mode==='all'})
}
export function rowIsReviewed(decisions:ReviewDecision[],kind:string,column:string,group:string,row:number):boolean {
 return !!allReviewDecision(decisions,kind,column,group)||decisions.some(a=>a.key===rowReviewKey(kind,column,group,row))
}
