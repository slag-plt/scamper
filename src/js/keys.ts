// Shared by the `html` and `reactive` libraries. It lives outside their folders for the
// reason browser.ts does: an export from one becomes a Scamper binding.

/**
 * @returns whether a program may know that this key was pressed. It listens to the whole
 *          page, so it could otherwise read along what someone types into a dialog, such as
 *          the one to sign in, or into a password field (#1005).
 */
export function isForPrograms(event: KeyboardEvent): boolean {
  const [target] = event.composedPath()
  // eslint-disable-next-line no-restricted-syntax -- a key was pressed, so there is a page
  return !(target instanceof Element) ||
    target.closest('dialog, [role="dialog"], input[type="password"]') === null
}
