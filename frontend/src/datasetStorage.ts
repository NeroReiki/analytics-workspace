// Transport-only adapter. Existing components keep the same File props and API payloads.
const PREFIX = 'STATSTUDIO_REF_V1:'
const CHUNK_BYTES = 8 * 1024 * 1024
const pending = new WeakMap<File, Promise<string>>()
const nativeFetch = globalThis.fetch.bind(globalThis)
const markerPattern = /^STATSTUDIO_REF_V1:[a-f0-9]{32}$/
async function uploadRequest(path: string, params: Record<string, string>, body?: Blob, signal?: AbortSignal): Promise<Record<string, unknown>> {
  const response = await nativeFetch(`/api/studio/upload/${path}?${new URLSearchParams(params)}`, {method:'POST',headers:{'Content-Type':'application/octet-stream'},body:body??new Uint8Array(0),signal})
  const json = await response.json() as Record<string,unknown>
  if (!response.ok || json.status !== 'ok') throw new Error(String(json.message ?? 'Dataset upload failed.'))
  return json
}
async function upload(file:File,signal?:AbortSignal):Promise<string> {
  if (file.size === PREFIX.length + 32) {
    const text = await file.text()
    if (markerPattern.test(text)) return text // immutable working revision returned by R
  }
  const started = await uploadRequest('start',{name:file.name,size:String(file.size)},undefined,signal)
  const id = String(started.id)
  if (!/^[a-f0-9]{32}$/.test(id)) throw new Error('Invalid dataset reference from server.')
  try {
    for(let offset=0;offset<file.size;offset+=CHUNK_BYTES) {
      const end=Math.min(offset+CHUNK_BYTES,file.size)
      const result=await uploadRequest('chunk',{id,offset:String(offset)},file.slice(offset,end),signal)
      if(Number(result.offset)!==end) throw new Error('Unexpected upload offset.')
    }
    await uploadRequest('finish',{id},undefined,signal)
    return PREFIX+id
  } catch (error) {
    void uploadRequest('abort',{id}).catch(()=>undefined)
    throw error
  }
}
async function reference(file:File,signal?:AbortSignal):Promise<string> {
  if(signal?.aborted) throw new DOMException('Operation cancelled.','AbortError')
  let result=pending.get(file)
  if(!result){result=upload(file,signal);pending.set(file,result);void result.catch(()=>{if(pending.get(file)===result)pending.delete(file)})}
  const value=await result
  if(signal?.aborted) throw new DOMException('Operation cancelled.','AbortError')
  return value
}
export async function referenceBytes(file:File,signal?:AbortSignal):Promise<Uint8Array<ArrayBuffer>> {
  return new TextEncoder().encode(await reference(file,signal))
}
export async function studioFetch(input:RequestInfo|URL,init?:RequestInit):Promise<Response> {
  if(init?.body instanceof File) {
    const body=await referenceBytes(init.body,init.signal??undefined)
    return nativeFetch(input,{...init,body})
  }
  return nativeFetch(input,init)
}
