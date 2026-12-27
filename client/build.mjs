// Builds the client into dist/: `node build.mjs [--optimize]`
import { execSync } from 'node:child_process'
import { cpSync, readFileSync, rmSync, writeFileSync } from 'node:fs'
import { fileURLToPath } from 'node:url'
import uglify from 'uglify-js'

process.chdir(fileURLToPath(new URL('.', import.meta.url)))

const optimize = process.argv.includes('--optimize')
const app = 'dist/app.js'

rmSync('dist', { recursive: true, force: true })
cpSync('static', 'dist', { recursive: true })
execSync(`npx elm make src/Main.elm --output=${app} ${optimize ? '--optimize' : ''}`, { stdio: 'inherit' })

if (optimize) {
  // The recipe from https://guide.elm-lang.org/optimization/asset_size
  const wrappers = ['F2', 'F3', 'F4', 'F5', 'F6', 'F7', 'F8', 'F9', 'A2', 'A3', 'A4', 'A5', 'A6', 'A7', 'A8', 'A9']
  const compressed = minify(readFileSync(app, 'utf8'), {
    mangle: false,
    compress: { pure_funcs: wrappers, pure_getters: true, keep_fargs: false, unsafe_comps: true, unsafe: true },
  })
  writeFileSync(app, minify(compressed, { compress: false, mangle: true }))
}

function minify(code, options) {
  const result = uglify.minify(code, options)
  if (result.error) throw result.error
  return result.code
}
