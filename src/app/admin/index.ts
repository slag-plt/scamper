import { createApp } from 'vue'
import AdminApp from './AdminApp.vue'
import { throwNull } from '../../utils'

createApp(AdminApp).mount(
  document.getElementById('app') ?? throwNull('no app element'),
)
