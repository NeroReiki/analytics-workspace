import react from '@vitejs/plugin-react'
import { defineConfig } from 'vite'
import { createReadStream, statSync } from 'node:fs'
import { fileURLToPath } from 'node:url'
import { join } from 'node:path'

// Stream exported datasets straight from disk; never build a GB-sized JS Blob.
const dataDir = fileURLToPath(new URL('../Data/statstudio/', import.meta.url))
export default defineConfig({
  plugins: [react(), {
    name: 'statstudio-local-download',
    configureServer(server) {
      server.middlewares.use((req,res,next)=>{
        const url = new URL(req.url ?? '/', 'http://localhost')
        const match = /^\/api\/studio\/download\/([a-f0-9]{32})$/.exec(url.pathname)
        if(!match) return next()
        if(req.method!=='GET'){res.statusCode=405;res.end();return}
        const path=join(dataDir,match[1],'export.csv')
        try {
          const size=statSync(path).size
          const name=(url.searchParams.get('name') ?? 'dataset.csv').replace(/[^a-zA-Z0-9_.-]/g,'_')
          res.setHeader('Content-Type','text/csv; charset=utf-8')
          res.setHeader('Content-Length',String(size))
          res.setHeader('Content-Disposition',`attachment; filename="${name}"`)
          res.setHeader('Cache-Control','no-store')
          const stream=createReadStream(path)
          stream.on('error',()=>res.destroy())
          res.on('close',()=>stream.destroy())
          stream.pipe(res)
        } catch {res.statusCode=404;res.end('Export unavailable.')}
      })
    },
  }],
  server: {
    host: '127.0.0.1',
    proxy: {
      '/api': {
        target: 'http://127.0.0.1:8000',
        changeOrigin: true,
        rewrite: (path) => path.replace(/^\/api/, ''),
        timeout: 0,
        proxyTimeout: 0,
      },
    },
  },
})
