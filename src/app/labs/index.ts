import { createApp } from 'vue'
import LabsApp from './LabsApp.vue'
import { throwNull } from '../../utils'

createApp(LabsApp).mount(
  document.getElementById('app') ?? throwNull('no app element'),
)
