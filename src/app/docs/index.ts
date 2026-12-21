import { createApp } from 'vue'
import DocsApp from './DocsApp.vue'
import { throwNull } from '../../utils'

// N.B., no `initializeLibs()`: the page reads only the doc registries, which
// are built from the library sources on first use (#489), so it neither
// fetches the precompiled library nor runs it.
createApp(DocsApp).mount(
  document.getElementById('app') ?? throwNull('no app element'),
)
