import { html } from "lit";

export default function BrowserIcon() {
  return html`
    <svg viewBox="0 0 24 24" fill="none" stroke="currentColor">
      <rect x="2" y="4" width="20" height="16" rx="2"></rect>
      <line x1="2" y1="9" x2="22" y2="9"></line>
      <circle cx="5.5" cy="6.5" r="0.6" fill="currentColor"></circle>
      <circle cx="8" cy="6.5" r="0.6" fill="currentColor"></circle>
    </svg>
  `;
}
