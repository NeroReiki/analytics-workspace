import { useState } from 'react'

type ConnectionStatus = 'idle' | 'checking' | 'connected' | 'error'

export default function App() {
  const [status, setStatus] = useState<ConnectionStatus>('idle')
  const [message, setMessage] = useState(
    'Click the button to check the connection to R.',
  )
  const [rVersion, setRVersion] = useState('')

  async function checkConnection() {
    setStatus('checking')
    setMessage('Connecting to the R server...')
    setRVersion('')

    try {
      const response = await fetch('/api/health', {
        signal: AbortSignal.timeout(10000),
        cache: 'no-store',
      })

      if (!response.ok) {
        throw new Error(`The server returned HTTP ${response.status}.`)
      }

      const result = await response.json()

      if (result.status !== 'ok') {
        throw new Error('The R server returned an unexpected response.')
      }

      setStatus('connected')
      setMessage('React is successfully connected to R.')
      setRVersion(
        typeof result.r_version === 'string' ? result.r_version : '',
      )
    } catch (error) {
      setStatus('error')
      setMessage(
        error instanceof Error
          ? `${error.message} Check that the R server is running on port 8000.`
          : 'Connection failed. Check that the R server is running.',
      )
    }
  }

  return (
    <main
      style={{
        maxWidth: 760,
        margin: '60px auto',
        padding: 32,
        fontFamily: 'Arial, sans-serif',
        textAlign: 'left',
      }}
    >
      <p style={{ color: '#14b8a6', fontWeight: 700 }}>
        DOMESTIC TOURISM ANALYTICS
      </p>

      <h1>DTS Analysis Workspace</h1>

      <p>
        Upload, profile, review and explore domestic tourism data.
      </p>

      <section
        style={{
          marginTop: 32,
          padding: 24,
          border: '1px solid #64748b',
          borderRadius: 16,
        }}
      >
        <h2>R server connection</h2>

        <p role="status" aria-live="polite">
          {message}
        </p>

        {rVersion && <p>{rVersion}</p>}

        <button
          type="button"
          onClick={checkConnection}
          disabled={status === 'checking'}
          style={{
            padding: '12px 20px',
            border: 0,
            borderRadius: 8,
            background: '#0f766e',
            color: '#ffffff',
            cursor: status === 'checking' ? 'wait' : 'pointer',
          }}
        >
          {status === 'checking' ? 'Connecting...' : 'Check connection'}
        </button>
      </section>
    </main>
  )
}