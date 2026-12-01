export const name = "expression-failure-test";
export async function init() {}
export function isPublic() { return false; }
export async function expressionCreate() {
  throw new Error("expression writer refused content");
}
export async function expressionGet() { return null; }
export function interactions() { return []; }
