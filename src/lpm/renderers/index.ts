import * as LPM from '../lang.js'
import type { ProgramRenderers, Shown } from '../program-renderers.js'
import { isVoid } from '../util.js'

export type TypeTest    = (v: LPM.Value) => boolean

/**
 * The ways to show a value, from which whoever runs a program picks (#779).
 * They are apart from *where* it is shown, which is what each `Renderer` is for.
 *
 * + `default` -- as itself: a drawing as a picture, a list as code.
 * + `debug` -- so as to show what it is made of.
 * + `text` -- in words and code alone.
 */
export const CATEGORIES = ['default', 'debug', 'text'] as const
export type Category = (typeof CATEGORIES)[number]

export const isCategory = (s: string): s is Category =>
  (CATEGORIES as readonly string[]).includes(s)

/** How to show a value, over and above what it is. */
export interface RenderOptions {
  /** `default` if left out. */
  category?: Category
  /**
   * Whether to only write that a value is an HTML element. An element is in one
   * place at a time, so showing it takes it from wherever it was.
   */
  leaveElements?: boolean
  /** The renderers of the program the value is from, if it has any. */
  program?: ProgramRenderers
}

/**
 * Whether rendering `v` puts nothing at all on the page.
 *
 * Void is the one value it is true of: both web renderers draw it as an element
 * taking up no space (#612). A surface that wraps a rendering in a container of
 * its own asks this first, so a statement producing only void leaves no empty
 * padded box behind (#635).
 */
export function drawsNothing (v: LPM.Value): boolean {
  return isVoid(v)
}

/**
 * Renders a value. `render` renders one nested inside it; unlike a renderer's
 * own `render`, it knows which values it is already inside (see loops.ts).
 * `options` are for a value that is not inside it, such as one it shows later.
 */
export type RenderFn<T> = (
  v: LPM.Value,
  render: (v: LPM.Value) => T,
  options: RenderOptions,
) => T

/**
 * A `Renderer<T>` pretty-prints values to type `T`. It also supports custom
 * renderers for specific types of interest.
 */
export abstract class Renderer<T> {
  private customRenderers: Record<Category, [TypeTest, RenderFn<T>][]> = {
    default: [],
    debug: [],
    text: [],
  }

  /** @param categories where `renderer` is used; `default` if none are given. */
  public registerCustomRenderer (
    typeTest: TypeTest,
    renderer: RenderFn<T>,
    ...categories: Category[]
  ): void {
    for (const category of categories.length === 0 ? ['default' as const] : categories) {
      this.customRenderers[category].push([typeTest, renderer])
    }
  }

  /**
   * @returns the renderer registered for `v` in `category` itself. Falling back
   *   on `default` is left to `render`, which may have better: in `text`, the
   *   text of a value that is otherwise a picture.
   */
  public getCustomRendererFor (
    v: LPM.Value,
    category: Category = 'default',
  ): RenderFn<T> | null {
    for (const [test, renderer] of this.customRenderers[category]) {
      if (test(v)) {
        return renderer
      }
    }
    return null
  }

  /**
   * @returns the renderer to try before anything else: the one that the
   *   category in `options` has for `v`. There is none in `default`, whose
   *   renderers come after the usual way to show a list and the like.
   */
  protected getChosenRendererFor (
    v: LPM.Value,
    { category = 'default' }: RenderOptions,
  ): RenderFn<T> | null {
    return category === 'default' ? null : this.getCustomRendererFor(v, category)
  }

  /**
   * @returns what the program's renderers show in place of `v`, if one of them
   *   is for it. They come before the ones registered here of the same category.
   */
  public replace (
    v: LPM.Value,
    { category = 'default', program }: RenderOptions,
  ): Shown | undefined {
    const chosen = program?.show(v, category)
    if (
      chosen !== undefined ||
      category === 'default' ||
      this.getCustomRendererFor(v, category) !== null
    ) {
      return chosen
    }
    const usual = program?.show(v, 'default')
    // In `text`, only words will do. For anything else but an error, `v` is
    // written as code.
    return category === 'text' &&
      usual !== undefined &&
      'value' in usual &&
      !(usual.value instanceof Error)
      ? undefined
      : usual
  }

  /** @returns whether a custom renderer shows `v` in `category`. */
  public hasCustomRendererFor (
    v: LPM.Value,
    category: Category = 'default',
  ): boolean {
    return (
      this.getCustomRendererFor(v) !== null ||
      this.getChosenRendererFor(v, { category }) !== null
    )
  }

  public abstract render (v: LPM.Value, options?: RenderOptions): T
}
