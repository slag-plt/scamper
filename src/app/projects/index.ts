import { createApp } from 'vue'
import ProjectsApp from './ProjectsApp.vue'
import { throwNull } from '../../utils'

createApp(ProjectsApp).mount(
  document.getElementById('app') ?? throwNull('no app element'),
)
