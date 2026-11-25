import type {ReactNode} from 'react'
import CleaningHistory from './CleaningHistory'
import type {HistoryEntry} from './CleaningHistory'
import type {ReviewDecision} from './QualityCentre'
import './CleaningWorkspace.css'
import './PreparationHistory.css'

type View = 'data' | 'changes'
type Props = {
  file: File; original: File; sheet: string; history: HistoryEntry[]; cursor: number;
  currentRows: number; originalRows: number; currentColumns: number;
  view: View; onViewChange: (view: View) => void;
  busy: boolean; accepted: ReviewDecision[];
  onUnaccept: (key: string) => void;
  onClearAccepted: () => void;
  onRemove: (index: number) => Promise<void>; onReset: () => Promise<void>;
  children: ReactNode;
}

function cell(value: string) {
  // Prevent spreadsheet formulas when decisions CSV is opened in Excel.
  const safe = /^[\s\uFEFF]*[=+\-@\t\r]/.test(value) ? "'" + value : value
  return '"' + safe.replace(/"/g, '""') + '"'
}
function exportDecisions(decisions: ReviewDecision[]) {
  const rows = [['Reviewed at (UTC)', 'Finding accepted as valid'], ...decisions.map(d => [d.at, d.label])]
  const csv = '\uFEFF' + rows.map(row => row.map(cell).join(',')).join('\r\n') + '\r\n'
  const url = URL.createObjectURL(new Blob([csv], {type:'text/csv;charset=utf-8'}))
  const a = document.createElement('a'); a.href=url; a.download='stat_studio_review_decisions.csv'
  document.body.appendChild(a); a.click(); a.remove(); window.setTimeout(()=>URL.revokeObjectURL(url),30000)
}

export default function PreparationHistory({file,original,sheet,history,cursor,currentRows,originalRows,currentColumns,view,onViewChange,busy,accepted,onUnaccept,onClearAccepted,onRemove,onReset,children}:Props) {
  const applied = history.slice(0,cursor)
  const latest = applied.length ? applied[applied.length - 1] : null
  return <div className="prep-history">
    <header className="prep-history-intro">
      <div className="clean-kicker">DATA PREPARATION WORKSPACE</div>
      <h2>History &amp; dataset preview</h2>
      <p>See your current worksheet and review every cleaning or transformation, all in one place.</p>
    </header>
    <div className="prep-history-summary" aria-label="Dataset summary">
      <div><span>Original rows</span><strong>{originalRows.toLocaleString()}</strong></div>
      <div><span>Working rows</span><strong>{currentRows.toLocaleString()}</strong></div>
      <div><span>Current columns</span><strong>{currentColumns.toLocaleString()}</strong></div>
      <div><span>Applied changes</span><strong>{cursor.toLocaleString()}</strong></div>
    </div>
    <nav className="prep-view-tabs" aria-label="Preparation workspace views">
      <button type="button" aria-current={view==='data'?'page':undefined} aria-pressed={view==='data'} className={view==='data'?'is-active':''} onClick={()=>onViewChange('data')}>
        <strong>Dataset preview</strong><small>Browse, search and compare rows</small>
      </button>
      <button type="button" aria-current={view==='changes'?'page':undefined} aria-pressed={view==='changes'} className={view==='changes'?'is-active':''} onClick={()=>onViewChange('changes')}>
        <strong>History &amp; export</strong><small>{cursor} changes · {accepted.length} accepted findings</small>
      </button>
    </nav>
    {view==='data' ? <section className="prep-tab-content" aria-label="Dataset preview">
      <div className="prep-latest-line">
        <span>{latest ? <>Latest change: <strong>{latest.label}</strong></> : 'No data changes applied yet. You are viewing the original values.'}</span>
        <button type="button" className="secondary" onClick={()=>onViewChange('changes')}>See changes &amp; downloads</button>
      </div>
      {children}
      <p className="prep-help">This table shows a paginated view. Use Download Excel or CSV under History &amp; export to save the full working dataset. Original files are never modified.</p>
    </section> : <section className="prep-tab-content prep-changes" aria-label="History and export">
      <section className="ss-review-decisions" aria-label="Accepted findings">
        <div className="ss-issues-head"><div><h3>Kept as valid</h3><p>Reviewed findings you chose to keep. These decisions do not change the data.</p></div><span className="ss-count">{accepted.length} accepted</span></div>
        {accepted.length ? <div className="ss-accepted-list">{accepted.map(d=><div className="ss-accepted-entry" key={d.key}><div><strong>{d.label}</strong><small>{new Date(d.at).toLocaleString()}</small></div><button type="button" className="secondary" disabled={busy} title="Reopen this finding" aria-label={`Reopen finding: ${d.label}`} onClick={()=>onUnaccept(d.key)}>×</button></div>)}</div> : <p className="ss-empty">No findings marked as valid.</p>}
        <div className="clean-buttons">
          <button type="button" className="secondary" disabled={!accepted.length || busy} onClick={()=>exportDecisions(accepted)}>Download review decisions CSV</button>
          <button type="button" className="secondary" disabled={!accepted.length || busy} onClick={()=>{
            if(window.confirm(`Remove all ${accepted.length} kept-as-valid review decisions?\n\nThis reopens the corresponding findings for review. It does NOT change the underlying dataset or undo cleaning operations.`)) onClearAccepted()
          }}>Clear all reviewed findings</button>
        </div>
      </section>
      <CleaningHistory file={file} original={original} sheet={sheet} history={history} cursor={cursor} busy={busy} onRemove={onRemove} onReset={onReset}/>
    </section>}
  </div>
}
