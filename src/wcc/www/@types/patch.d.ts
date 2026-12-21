// Patches for type declarations.

interface Window {
  initialData: any
  showOpenFilePicker(option?: any): Promise<[FileSystemFileHandle]>
  showSaveFilePicker(option?: any): Promise<FileSystemFileHandle>

  require: any
  Alpine: any
}

declare namespace WebAssembly {
  const promising: (<T extends unknown[], R>(func: (...args: T) => R) => (...args: T) => Promise<R>) | undefined
  class Suspending {
    constructor(func: (...args: any[]) => Promise<any>)
  }
}

declare let monaco: any
