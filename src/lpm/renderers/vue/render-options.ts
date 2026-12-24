import type { InjectionKey, Ref } from 'vue'
import type { RenderOptions } from '../index'

/** How to show the values below the component that provides this. */
export const RenderOptionsKey: InjectionKey<Readonly<Ref<RenderOptions>>> =
  Symbol('RenderOptions')
