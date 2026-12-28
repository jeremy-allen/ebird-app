library(shiny)
library(bslib)
library(mapgl)
library(sf)
library(dplyr)
library(tibble)
library(lubridate)
library(htmltools)

if (!exists("fetch_taxonomy", mode = "function")) {
  source("R/ebird_api.R")
}
if (!exists("build_info_dialog", mode = "function")) {
  source("R/info_page.R")
}

# Georgia is always the base region; adjacent states are toggled right above the map.
BASE_REGION <- "US-GA"

ADJACENT_STATE_CHOICES <- c(
  "NC" = "US-NC",
  "SC" = "US-SC",
  "TN" = "US-TN",
  "AL" = "US-AL",
  "FL" = "US-FL"
)

DAY_WINDOW_CHOICES <- c(
  "7 days"  = "7",
  "14 days" = "14",
  "30 days" = "30"
)

CARD_TOOLTIP_STYLE <- tooltip_style(
  background_color = "#141413",
  background_opacity = 0.98,
  text_color = "#F4F3EC",
  border_color = "#141413",
  border_width = "1px",
  border_radius = "0px",
  padding = "0px",
  max_width = "320px",
  shadow = TRUE,
  shadow_color = "rgba(20, 20, 19, 0.22)",
  shadow_size = "0 20px 44px",
  offset = 14
)

CARD_POPUP_STYLE <- popup_style(
  background_color = "#141413",
  background_opacity = 0.99,
  text_color = "#F4F3EC",
  border_color = "#141413",
  border_width = "1px",
  border_radius = "0px",
  padding = "0px",
  max_width = "328px",
  shadow = TRUE,
  shadow_color = "rgba(20, 20, 19, 0.28)",
  shadow_size = "0 22px 48px",
  offset = 14
)

APP_CSS <- "
:root {
  --paper: #F4F3EC;
  --ink: #141413;
  --ink-soft: #4F4D47;
  --ink-muted: #86837A;
  --rule: rgba(20, 20, 19, 0.14);
  --rule-strong: rgba(20, 20, 19, 0.34);
  --accent-1: #C24127;
  --accent-2: #2F5B78;
  --accent-old: #8C897F;
  --font-display: 'Cochin', 'Cormorant Infant', Georgia, serif;
  --font-ui: 'Avenir Next', 'DM Sans', -apple-system, BlinkMacSystemFont, sans-serif;
}

* {
  box-sizing: border-box;
}

html, body {
  margin: 0;
  padding: 0;
  background-color: var(--paper) !important;
  color: var(--ink) !important;
  font-family: var(--font-ui) !important;
  font-variant-numeric: tabular-nums;
  -webkit-font-smoothing: antialiased;
}

.container-fluid {
  padding: 0 !important;
}

/* Top perimeter hairline bar */
.atlas-topbar {
  width: 100%;
  padding: 8px 36px;
  border-bottom: 1px solid var(--rule);
  display: flex;
  flex-wrap: wrap;
  align-items: center;
  justify-content: space-between;
  gap: 8px 20px;
}

@media (max-width: 640px) {
  .atlas-topbar, .specimen-band, .note-strip, .telemetry-rail, .index-section, .atlas-footer, .info-topbar, .info-body, .info-footer {
    padding-left: 20px !important;
    padding-right: 20px !important;
  }
}

.topbar-left {
  display: flex;
  flex-wrap: wrap;
  align-items: center;
  gap: 8px 18px;
}

.atlas-brand {
  display: inline-flex;
  align-items: center;
  gap: 8px;
}

.atlas-logo {
  display: block;
  height: 24px;
  width: auto;
  margin: -3px 0;
  flex: 0 0 auto;
  user-select: none;
}

@media (prefers-reduced-motion: no-preference) {
  .atlas-logo {
    transition: transform 260ms cubic-bezier(0.22, 1, 0.36, 1);
    transform-origin: 55% 75%;
  }

  .atlas-brand:hover .atlas-logo {
    transform: rotate(-4deg) translateY(-1px);
  }
}

.atlas-wordmark {
  font-size: 11.5px;
  font-weight: 500;
  letter-spacing: 0.18em;
  text-transform: uppercase;
  color: var(--ink);
  white-space: nowrap;
}

.search-inline {
  display: flex;
  flex-wrap: wrap;
  align-items: center;
  gap: 8px 12px;
}

.search-inline .shiny-input-container {
  margin-bottom: 0 !important;
  width: auto !important;
}

.search-inline input.form-control {
  background: transparent !important;
  border: none !important;
  border-bottom: 1px solid var(--rule-strong) !important;
  border-radius: 0 !important;
  box-shadow: none !important;
  padding: 3px 2px !important;
  font-family: var(--font-ui) !important;
  font-size: 13px !important;
  color: var(--ink) !important;
  width: 195px;
  height: auto !important;
  transition: border-color 150ms ease, width 200ms ease;
}

.search-inline input.form-control:focus {
  border-bottom-color: var(--ink) !important;
  width: 220px;
}

.search-inline input.form-control::placeholder {
  color: var(--ink-muted) !important;
}

.confirm-inline {
  display: inline-flex;
  flex-wrap: wrap;
  align-items: center;
  gap: 6px 10px;
}

.quiet-link-btn {
  background: transparent !important;
  border: none !important;
  border-bottom: 1px solid var(--ink) !important;
  border-radius: 0 !important;
  padding: 0 0 1px 0 !important;
  font-family: var(--font-ui) !important;
  font-size: 12.5px !important;
  font-weight: 500 !important;
  color: var(--ink) !important;
  box-shadow: none !important;
  transition: color 140ms ease, border-color 140ms ease;
}

.quiet-link-btn:hover {
  color: var(--accent-1) !important;
  border-bottom-color: var(--accent-1) !important;
}

.topbar-right {
  display: flex;
  flex-wrap: wrap;
  align-items: center;
  gap: 18px;
  font-size: 12px;
  color: var(--ink-muted);
}

.topbar-right a {
  color: var(--ink-muted);
  text-decoration: none;
  transition: color 140ms ease;
}

.topbar-right a:hover {
  color: var(--ink);
}

.topbar-nav-btn,
.footer-link-btn {
  background: transparent !important;
  border: none !important;
  border-radius: 0 !important;
  padding: 0 !important;
  font-family: var(--font-ui) !important;
  font-size: 12px !important;
  font-weight: 400 !important;
  color: var(--ink-muted) !important;
  cursor: pointer;
  box-shadow: none !important;
  transition: color 140ms ease;
}

.topbar-nav-btn:hover,
.footer-link-btn:hover {
  color: var(--ink) !important;
}

.topbar-nav-btn:focus-visible,
.footer-link-btn:focus-visible {
  outline: 1px solid var(--ink);
  outline-offset: 3px;
}

.basemap-inline {
  display: inline-flex;
  align-items: center;
  gap: 6px;
}

.basemap-inline .shiny-input-container {
  margin-bottom: 0 !important;
  width: auto !important;
}

.basemap-inline .shiny-options-group {
  display: inline-flex;
  align-items: center;
  gap: 10px;
}

.basemap-inline .radio-inline {
  margin: 0 !important;
  padding: 0 !important;
  cursor: pointer;
}

.basemap-inline input[type='radio'] {
  display: none;
}

.basemap-inline input[type='radio'] + span {
  font-size: 12px;
  color: var(--ink-muted);
  transition: color 140ms ease;
}

.basemap-inline input[type='radio']:checked + span {
  color: var(--ink);
  font-weight: 500;
  text-decoration: underline;
  text-underline-offset: 4px;
}

/* Missing API key notice (minimalist hairline bar, no heavy box) */
.key-warning {
  padding: 10px 36px;
  border-bottom: 1px solid rgba(194, 65, 39, 0.35);
  color: var(--accent-1);
  font-size: 12.5px;
}

/* Upper specimen bar (single compact row on desktop) */
.specimen-band {
  width: 100%;
  padding: 8px 36px;
  border-bottom: 1px solid var(--rule);
  display: flex;
  flex-wrap: wrap;
  align-items: center;
  justify-content: space-between;
  gap: 8px 24px;
}

.specimen-left {
  flex: 1 1 260px;
  min-width: 0;
}

.specimen-title-row {
  display: flex;
  flex-wrap: wrap;
  align-items: baseline;
  gap: 4px 12px;
}

.specimen-title {
  font-family: var(--font-display);
  font-style: normal;
  font-weight: 400;
  font-size: clamp(22px, 2.2vw, 28px);
  line-height: 1.1;
  letter-spacing: -0.014em;
  color: var(--ink);
  margin: 0;
}

.specimen-id {
  font-size: 12px;
  font-weight: 500;
  letter-spacing: 0.06em;
  color: var(--accent-1);
  white-space: nowrap;
}

.specimen-id-label {
  color: var(--ink-muted);
  font-weight: 400;
  letter-spacing: 0;
  margin-right: 4px;
}

.specimen-sci,
.telemetry-sci {
  font-family: var(--font-display);
  font-style: italic;
  font-size: 14.5px;
  color: var(--ink-soft);
}

.specimen-family {
  font-size: 12.5px;
  color: var(--ink-muted);
}

.candidate-select-wrap {
  display: inline-block;
  min-width: 175px;
  max-width: 230px;
}

.candidate-select-wrap .shiny-input-container {
  margin-bottom: 0 !important;
}

.candidate-select-wrap select.form-select,
.candidate-select-wrap .selectize-input {
  background: transparent !important;
  border: none !important;
  border-bottom: 1px solid var(--rule-strong) !important;
  border-radius: 0 !important;
  box-shadow: none !important;
  padding: 2px 22px 2px 2px !important;
  font-family: var(--font-ui) !important;
  font-size: 12.5px !important;
  color: var(--ink) !important;
  min-height: 24px !important;
}

.editorial-cta {
  background: var(--ink) !important;
  color: var(--paper) !important;
  border: 1px solid var(--ink) !important;
  border-radius: 0 !important;
  padding: 3px 11px !important;
  font-family: var(--font-ui) !important;
  font-size: 12px !important;
  font-weight: 500 !important;
  letter-spacing: 0.02em;
  white-space: nowrap;
  box-shadow: none !important;
  transition: background-color 150ms ease, border-color 150ms ease, color 150ms ease;
}

.editorial-cta:hover {
  background: var(--accent-1) !important;
  border-color: var(--accent-1) !important;
  color: #FFFFFF !important;
}

.editorial-cta.editorial-cta-secondary {
  background: transparent !important;
  color: var(--ink) !important;
  border-color: var(--rule-strong) !important;
}

.editorial-cta.editorial-cta-secondary:hover {
  background: transparent !important;
  color: var(--accent-1) !important;
  border-color: var(--accent-1) !important;
}

.editorial-cta.is-confirmed {
  background: transparent !important;
  color: var(--ink-muted) !important;
  border-color: var(--rule) !important;
}

.editorial-cta.is-confirmed:hover {
  color: var(--ink) !important;
  border-color: var(--rule-strong) !important;
  background: transparent !important;
}

.quick-examples {
  display: inline-flex;
  flex-wrap: wrap;
  align-items: baseline;
  gap: 6px 8px;
  font-size: 12px;
  color: var(--ink-muted);
}

.quick-example-btn {
  background: transparent !important;
  border: none !important;
  padding: 0 !important;
  font-family: var(--font-ui) !important;
  font-size: 12px !important;
  color: var(--ink-soft) !important;
  text-decoration: underline;
  text-underline-offset: 4px;
  text-decoration-color: var(--rule-strong);
  box-shadow: none !important;
}

.quick-example-btn:hover {
  color: var(--accent-1) !important;
  text-decoration-color: var(--accent-1);
}

/* Right-aligned single-row editorial controls (wraps gracefully on smaller viewports) */
.specimen-controls {
  display: flex;
  flex-direction: row;
  flex-wrap: wrap;
  align-items: center;
  justify-content: flex-end;
  gap: 6px 14px;
  font-size: 12.5px;
  color: var(--ink-soft);
  flex-shrink: 0;
}

@media (max-width: 1080px) {
  .specimen-controls {
    justify-content: flex-start;
  }
}

.control-line {
  display: inline-flex;
  flex-wrap: wrap;
  align-items: center;
  gap: 6px 13px;
}

.control-sep {
  color: rgba(20, 20, 19, 0.25);
  user-select: none;
}

@media (max-width: 640px) {
  .control-sep {
    display: none;
  }
}

.base-state-lock {
  display: inline-flex;
  align-items: center;
  gap: 6px;
  color: var(--ink);
  font-weight: 500;
}

.base-sq {
  width: 10px;
  height: 10px;
  background: var(--ink);
  border: 1px solid var(--ink);
  display: inline-block;
}

/* Custom architectural 10px square checkboxes for Shiny inputs */
.specimen-controls .shiny-input-container {
  margin-bottom: 0 !important;
  width: auto !important;
}

.specimen-controls .shiny-options-group {
  display: flex;
  flex-wrap: wrap;
  align-items: center;
  gap: 6px 13px;
}

.specimen-controls .checkbox-inline,
.specimen-controls .checkbox label,
.specimen-controls .form-check {
  display: inline-flex !important;
  align-items: center !important;
  gap: 6px !important;
  margin: 0 !important;
  padding: 0 !important;
  font-size: 12.5px !important;
  color: var(--ink-muted);
  cursor: pointer;
  min-height: 0 !important;
}

.specimen-controls .checkbox-inline input[type='checkbox'],
.specimen-controls .checkbox input[type='checkbox'],
.specimen-controls input[type='checkbox'] {
  appearance: none !important;
  -webkit-appearance: none !important;
  position: static !important;
  float: none !important;
  top: auto !important;
  left: auto !important;
  width: 10px !important;
  height: 10px !important;
  margin: 0 !important;
  padding: 0 !important;
  border: 1px solid var(--rule-strong) !important;
  border-radius: 0 !important;
  background: transparent !important;
  box-shadow: none !important;
  cursor: pointer;
  flex-shrink: 0;
  transition: border-color 140ms ease, background-color 140ms ease;
}

.specimen-controls input[type='checkbox']:checked {
  border-color: var(--accent-1) !important;
  background-color: var(--accent-1) !important;
  background-image: none !important;
}

.specimen-controls input[type='checkbox']:checked + span,
.specimen-controls .form-check-input:checked ~ .form-check-label {
  color: var(--ink) !important;
  font-weight: 500;
}

/* Inline text-link lookback window radios */
.window-line {
  display: inline-flex;
  align-items: center;
  gap: 10px;
  color: var(--ink-muted);
}

.window-line .radio-inline {
  margin: 0 !important;
  padding: 0 !important;
  cursor: pointer;
}

.window-line input[type='radio'] {
  display: none;
}

.window-line input[type='radio'] + span {
  font-size: 12.5px;
  color: var(--ink-muted);
  transition: color 140ms ease;
}

.window-line input[type='radio']:hover + span {
  color: var(--ink);
}

.window-line input[type='radio']:checked + span {
  color: var(--ink);
  font-weight: 500;
  text-decoration: underline;
  text-underline-offset: 4px;
}

/* Edge-to-edge borderless WebGL map stage on museum off-white */
.map-stage {
  width: 100%;
  padding: 0;
}

.map-frame {
  width: 100%;
  height: calc(100dvh - 135px);
  min-height: 540px;
  max-height: 900px;
  position: relative;
}

/* Flush borderless specimen photo aperture on the left edge of the map */
.photo-rail-clip {
  position: absolute;
  inset: 0;
  overflow: hidden;
  clip-path: inset(0);
  pointer-events: none;
  z-index: 15;
}

.photo-aperture {
  pointer-events: none;
  position: absolute;
  top: 0;
  left: 0;
  bottom: 0;
  width: 40%;
  max-width: 40%;
  background: transparent;
  border: none;
  box-shadow: none;
  overflow: hidden;
  opacity: 0;
  visibility: hidden;
  transform: translateX(-100%);
  transition:
    transform 360ms cubic-bezier(0.22, 1, 0.36, 1),
    opacity 240ms ease,
    visibility 0s linear 360ms;
}

.photo-aperture.is-open {
  pointer-events: auto;
  opacity: 1;
  visibility: visible;
  transform: translateX(0);
  transition:
    transform 420ms cubic-bezier(0.22, 1, 0.36, 1),
    opacity 260ms ease,
    visibility 0s linear 0s;
}

.photo-stage {
  position: relative;
  width: 100%;
  height: 100%;
  overflow: hidden;
  cursor: grab;
  touch-action: none;
  user-select: none;
  -webkit-user-select: none;
  mask-image: linear-gradient(
    to right,
    #000 0%,
    #000 54%,
    rgba(0, 0, 0, 0.92) 62%,
    rgba(0, 0, 0, 0.72) 71%,
    rgba(0, 0, 0, 0.42) 81%,
    rgba(0, 0, 0, 0.14) 91%,
    transparent 100%
  );
}

/* Soft bottom scrim inside the masked stage so it dissolves in lockstep with the photo */
.photo-stage::after {
  content: '';
  position: absolute;
  left: 0;
  right: 0;
  bottom: 0;
  height: 92px;
  background: linear-gradient(
    to top,
    rgba(20, 20, 19, 0.74) 0%,
    rgba(20, 20, 19, 0.32) 58%,
    rgba(20, 20, 19, 0) 100%
  );
  pointer-events: none;
  z-index: 2;
}

.photo-stage.is-dragging {
  cursor: grabbing;
}

.photo-pan-img {
  position: absolute;
  top: 0;
  left: 0;
  max-width: none !important;
  max-height: none !important;
  display: block;
  pointer-events: none;
  opacity: 0;
  transition: opacity 280ms ease;
  will-change: transform;
}

.photo-pan-img.is-ready {
  opacity: 1;
}

.photo-pan-img.is-centering {
  transition: transform 280ms cubic-bezier(0.22, 1, 0.36, 1), opacity 280ms ease;
}

.photo-close-btn {
  position: absolute;
  top: 14px;
  left: 14px;
  z-index: 4;
  width: 24px;
  height: 24px;
  padding: 0;
  border: 1px solid rgba(244, 243, 236, 0.28);
  background: rgba(20, 20, 19, 0.62);
  color: #F4F3EC;
  font-family: var(--font-ui);
  font-size: 14px;
  line-height: 1;
  display: flex;
  align-items: center;
  justify-content: center;
  cursor: pointer;
  transition: background-color 140ms ease, border-color 140ms ease;
}

.photo-close-btn:hover {
  background: #141413;
  border-color: #F4F3EC;
}

/* Kept outside the masked stage and constrained to the opaque left zone so links stay crisp */
.photo-caption {
  position: absolute;
  left: 0;
  bottom: 0;
  width: 64%;
  z-index: 3;
  padding: 0 10px 10px 12px;
  color: rgba(244, 243, 236, 0.9);
  font-size: 10.5px;
  line-height: 1.35;
  text-shadow: 0 1px 2px rgba(20, 20, 19, 0.45);
  pointer-events: none;
}

.photo-caption-sci {
  display: block;
  font-family: var(--font-display);
  font-style: italic;
  font-size: 13.5px;
  color: #F4F3EC;
  margin-bottom: 2px;
}

.photo-drag-hint {
  display: block;
  letter-spacing: 0.08em;
  text-transform: uppercase;
  font-size: 9.5px;
  color: rgba(244, 243, 236, 0.78);
  margin-bottom: 3px;
  transition: opacity 240ms ease;
}

.photo-aperture.has-dragged .photo-drag-hint {
  opacity: 0;
}

.photo-credit-link {
  pointer-events: auto;
  color: rgba(244, 243, 236, 0.86) !important;
  text-decoration: none;
  border-bottom: 1px solid rgba(244, 243, 236, 0.42);
  transition: color 140ms ease, border-color 140ms ease;
}

.photo-credit-link:hover {
  color: #F4F3EC !important;
  border-bottom-color: #F4F3EC;
}

.photo-reopen-tab {
  pointer-events: none;
  position: absolute;
  top: 14px;
  left: 14px;
  z-index: 16;
  padding: 7px 11px;
  background: rgba(244, 243, 236, 0.94);
  border: 1px solid var(--rule-strong);
  box-shadow: 0 2px 10px rgba(20, 20, 19, 0.08);
  color: var(--ink);
  font-family: var(--font-ui);
  font-size: 11px;
  font-weight: 500;
  letter-spacing: 0.1em;
  text-transform: uppercase;
  cursor: pointer;
  opacity: 0;
  visibility: hidden;
  transform: translateY(-4px);
  transition:
    opacity 160ms ease,
    transform 180ms cubic-bezier(0.22, 1, 0.36, 1),
    visibility 0s linear 180ms,
    color 140ms ease,
    border-color 140ms ease;
}

.photo-reopen-tab.is-visible {
  pointer-events: auto;
  opacity: 1;
  visibility: visible;
  transform: translateY(0);
  transition:
    opacity 220ms ease 140ms,
    transform 220ms cubic-bezier(0.22, 1, 0.36, 1) 140ms,
    visibility 0s linear 0s,
    color 140ms ease,
    border-color 140ms ease;
}

.photo-reopen-tab:hover {
  color: var(--accent-1);
  border-color: var(--ink);
}

/* Gently warm Carto Positron canvas into museum off-white without affecting hover placards */
.map-frame .maplibregl-canvas {
  filter: sepia(0.09) brightness(1.01) contrast(0.98);
}

.map-frame .maplibregl-ctrl-group {
  background: rgba(244, 243, 236, 0.92) !important;
  border: 1px solid var(--rule) !important;
  border-radius: 0 !important;
  box-shadow: none !important;
}

.map-frame .maplibregl-ctrl-group button + button {
  border-top: 1px solid var(--rule) !important;
}

.map-frame .maplibregl-ctrl-scale {
  background: rgba(244, 243, 236, 0.85) !important;
  border-color: var(--ink-muted) !important;
  color: var(--ink-soft) !important;
  font-family: var(--font-ui) !important;
  font-size: 10.5px !important;
}

.map-frame .maplibregl-ctrl-attrib {
  background: rgba(244, 243, 236, 0.72) !important;
  color: var(--ink-muted) !important;
  font-family: var(--font-ui) !important;
  font-size: 10px !important;
}

.map-frame .maplibregl-ctrl-attrib a {
  color: var(--ink-muted) !important;
}

/* Sumi-ink hover & click placards with Cochin upright title */
.maplibregl-popup {
  z-index: 30;
}

.maplibregl-popup-tip {
  border-top-color: #141413 !important;
  border-bottom-color: #141413 !important;
  border-left-color: #141413 !important;
  border-right-color: #141413 !important;
}

.maplibregl-popup-close-button {
  color: rgba(244, 243, 236, 0.6) !important;
  font-size: 17px !important;
  right: 10px !important;
  top: 9px !important;
  width: 22px;
  height: 22px;
  border-radius: 0 !important;
  display: flex;
  align-items: center;
  justify-content: center;
}

.maplibregl-popup-close-button:hover {
  color: #F4F3EC !important;
  background: rgba(244, 243, 236, 0.1) !important;
}

.museum-placard {
  font-family: var(--font-ui);
  font-variant-numeric: tabular-nums;
  padding: 16px 18px 15px 18px;
  min-width: 280px;
  max-width: 320px;
  color: #F4F3EC;
  background: #141413;
}

.pl-top {
  display: flex;
  align-items: baseline;
  justify-content: space-between;
  gap: 12px;
  font-size: 10.5px;
  letter-spacing: 0.08em;
  text-transform: uppercase;
  padding-bottom: 9px;
}

.pl-meta-top {
  color: rgba(244, 243, 236, 0.8);
  font-weight: 500;
}

.pl-recency {
  font-weight: 500;
  white-space: nowrap;
}

.pl-rule {
  border-top: 1px solid rgba(244, 243, 236, 0.16);
}

.pl-head {
  padding: 10px 0 11px 0;
}

.pl-loc {
  font-family: var(--font-display);
  font-style: normal;
  font-weight: 400;
  font-size: 21px;
  line-height: 1.2;
  color: #F4F3EC;
}

.pl-species {
  display: flex;
  align-items: baseline;
  justify-content: space-between;
  gap: 10px;
  margin-top: 6px;
  font-size: 12px;
}

.pl-sp-text {
  color: rgba(244, 243, 236, 0.62);
}

.pl-sp-text em {
  font-family: var(--font-display);
  font-style: italic;
  font-size: 13px;
}

.pl-code {
  font-weight: 500;
  letter-spacing: 0.05em;
  flex-shrink: 0;
}

.pl-grid {
  display: grid;
  grid-template-columns: repeat(2, minmax(0, 1fr));
  gap: 10px 16px;
  padding: 11px 0;
  font-size: 12.5px;
}

.pl-label {
  font-size: 10.5px;
  color: rgba(244, 243, 236, 0.52);
  margin-bottom: 2px;
}

.pl-val {
  color: #F4F3EC;
  font-weight: 500;
  line-height: 1.25;
}

.pl-soft {
  color: rgba(244, 243, 236, 0.82);
  font-weight: 400;
}

.pl-sub {
  font-size: 11px;
  color: rgba(244, 243, 236, 0.56);
  margin-top: 1px;
}

.pl-ids {
  display: flex;
  justify-content: space-between;
  gap: 10px;
  padding-top: 9px;
  font-size: 11px;
  color: rgba(244, 243, 236, 0.52);
}

.pl-hint {
  margin-top: 9px;
  font-size: 11px;
  color: rgba(244, 243, 236, 0.52);
}

.pl-actions {
  display: flex;
  flex-wrap: wrap;
  gap: 16px;
  margin-top: 10px;
  padding-top: 10px;
}

.pl-link {
  font-size: 12px;
  font-weight: 500;
  color: #F4F3EC !important;
  text-decoration: none;
  border-bottom: 1px solid rgba(244, 243, 236, 0.55);
  padding-bottom: 1px;
  transition: color 140ms ease, border-color 140ms ease;
}

.pl-link:hover {
  color: #E56B4E !important;
  border-bottom-color: #E56B4E;
}

/* Selected checklist whisper strip */
.note-strip {
  width: 100%;
  padding: 14px 36px;
  border-top: 1px solid var(--rule);
}

.note-strip-head {
  display: flex;
  flex-wrap: wrap;
  align-items: baseline;
  justify-content: space-between;
  gap: 12px;
  font-size: 12.5px;
}

.note-strip-meta {
  display: flex;
  flex-wrap: wrap;
  align-items: baseline;
  gap: 6px 16px;
}

.note-tag {
  font-size: 11px;
  font-weight: 500;
  letter-spacing: 0.14em;
  text-transform: uppercase;
  color: var(--accent-1);
}

.note-body {
  margin: 7px 0 0 0;
  font-size: 13.5px;
  color: var(--ink-soft);
  max-width: 78ch;
  line-height: 1.5;
}

/* Bottom perimeter telemetry rail */
.telemetry-rail {
  width: 100%;
  padding: 12px 36px;
  border-top: 1px solid var(--rule);
  border-bottom: 1px solid var(--rule);
  display: flex;
  flex-wrap: wrap;
  align-items: center;
  justify-content: space-between;
  gap: 10px 24px;
  font-size: 12px;
  color: var(--ink-muted);
}

.legend-strip {
  display: flex;
  flex-wrap: wrap;
  align-items: center;
  gap: 10px 20px;
}

.legend-item {
  display: inline-flex;
  align-items: center;
  gap: 6px;
}

.legend-dot {
  width: 8px;
  height: 8px;
  border-radius: 999px;
  display: inline-block;
}

.legend-ring {
  width: 10px;
  height: 10px;
  border-radius: 999px;
  border: 1.3px solid var(--ink);
  display: inline-block;
}

/* Editorial Report Index below the fold */
.index-section {
  width: 100%;
  padding: 44px 36px 48px 36px;
}

.index-header {
  display: flex;
  flex-wrap: wrap;
  align-items: flex-end;
  justify-content: space-between;
  gap: 16px 24px;
  padding-bottom: 16px;
  border-bottom: 1px solid var(--rule);
}

.index-title {
  font-family: var(--font-display);
  font-style: normal;
  font-weight: 400;
  font-size: 28px;
  line-height: 1.15;
  color: var(--ink);
  margin: 0;
}

.index-sub {
  margin: 6px 0 0 0;
  font-size: 13px;
  color: var(--ink-soft);
  max-width: 60ch;
}

.index-controls {
  display: flex;
  align-items: baseline;
  gap: 18px;
}

.index-controls .shiny-input-container {
  margin-bottom: 0 !important;
  width: auto !important;
}

.index-controls input.form-control {
  background: transparent !important;
  border: none !important;
  border-bottom: 1px solid var(--rule-strong) !important;
  border-radius: 0 !important;
  box-shadow: none !important;
  padding: 2px 2px !important;
  font-size: 12.5px !important;
  color: var(--ink) !important;
  width: 190px;
  height: auto !important;
}

.index-controls input.form-control:focus {
  border-bottom-color: var(--ink) !important;
}

.index-row {
  display: grid;
  grid-template-columns: minmax(0, 1fr) auto;
  gap: 8px 24px;
  align-items: baseline;
  padding: 13px 0;
  border-bottom: 1px solid var(--rule);
  cursor: pointer;
  transition: padding-left 160ms cubic-bezier(0.22, 1, 0.36, 1);
}

.index-row:hover {
  padding-left: 8px;
}

.index-row:hover .index-loc {
  color: var(--accent-1);
}

.index-loc {
  font-size: 15px;
  color: var(--ink);
  transition: color 140ms ease;
}

.index-meta {
  display: flex;
  flex-wrap: wrap;
  align-items: baseline;
  justify-content: flex-end;
  gap: 6px 18px;
  font-size: 12.5px;
  color: var(--ink-muted);
}

.index-state {
  color: var(--ink);
  font-weight: 500;
}

.index-ext {
  color: var(--ink-soft);
  text-decoration: none;
  border-bottom: 1px solid var(--rule-strong);
  padding-bottom: 1px;
}

.index-ext:hover {
  color: var(--accent-1);
  border-bottom-color: var(--accent-1);
}

.index-empty {
  padding: 26px 0;
  font-size: 13.5px;
  color: var(--ink-muted);
}

.atlas-footer {
  width: 100%;
  padding: 16px 36px 24px 36px;
  border-top: 1px solid var(--rule);
  display: flex;
  flex-wrap: wrap;
  align-items: center;
  justify-content: space-between;
  gap: 10px 24px;
  font-size: 12px;
  color: var(--ink-muted);
}

/* Subtle Shiny notifications styled in sumi-ink */
.shiny-notification {
  background-color: #141413 !important;
  color: #F4F3EC !important;
  border: 1px solid #141413 !important;
  border-radius: 0 !important;
  font-family: var(--font-ui) !important;
  font-size: 12.5px !important;
  opacity: 0.96 !important;
}

.shiny-notification-close {
  color: rgba(244, 243, 236, 0.7) !important;
}

/* Editorial Info page native modal <dialog> */
dialog.info-page {
  width: 100vw;
  max-width: 100vw;
  height: 100dvh;
  max-height: 100dvh;
  margin: 0;
  padding: 0;
  border: none;
  border-radius: 0;
  background-color: var(--paper);
  color: var(--ink);
  overflow: auto;
}

dialog.info-page[open] {
  display: flex;
  flex-direction: column;
}

dialog.info-page:modal {
  overscroll-behavior: contain;
}

dialog.info-page::backdrop {
  overflow: hidden;
  overscroll-behavior: contain;
  background: rgba(20, 20, 19, 0.36);
}

.info-shell {
  min-height: 100%;
  flex: 1 0 auto;
  display: flex;
  flex-direction: column;
}

.info-topbar {
  position: sticky;
  top: 0;
  z-index: 5;
  width: 100%;
  padding: 14px 36px;
  background: var(--paper);
  border-bottom: 1px solid var(--rule);
  display: flex;
  flex-wrap: wrap;
  align-items: center;
  justify-content: space-between;
  gap: 12px 24px;
}

.info-crumb {
  font-size: 11.5px;
  letter-spacing: 0.14em;
  text-transform: uppercase;
  color: var(--ink-muted);
}

.info-close-form {
  margin: 0;
}

.info-body {
  position: relative;
  width: 100%;
  max-width: 1060px;
  margin: 0 auto;
  padding: 40px 36px 76px 36px;
  flex: 1 0 auto;
}

.info-hero {
  padding-bottom: 34px;
  display: grid;
  grid-template-columns: minmax(0, 1fr) 342px;
  gap: 24px 44px;
  align-items: center;
}

.info-hero-text {
  min-width: 0;
}

/* Plate I: Three-slit printmaker's split-registration triptych */
.info-plate-figure {
  margin: 0;
  width: 342px;
  justify-self: end;
}

.info-plate-triptych {
  position: relative;
  display: grid;
  grid-template-columns: repeat(3, 106px);
  gap: 12px;
  height: 248px;
  padding: 6px 0;
}

.info-plate-slit {
  position: relative;
  width: 106px;
  height: 236px;
  overflow: hidden;
  border: 1px solid var(--rule-strong);
  background: var(--paper);
}

.info-plate-slit-1 {
  background: rgba(47, 91, 120, 0.09);
  border-color: rgba(47, 91, 120, 0.34);
  transform: translateY(14px);
}

.info-plate-slit-2 {
  background: var(--ink);
  border-color: var(--ink);
  transform: translateY(-10px);
}

.info-plate-slit-3 {
  background: var(--paper);
  border-color: var(--rule-strong);
  transform: translateY(8px);
}

/* Vermilion printmaker registration ticks on the specimen slit */
.info-plate-slit-3::before,
.info-plate-slit-3::after {
  content: '';
  position: absolute;
  z-index: 2;
  pointer-events: none;
}

.info-plate-slit-3::before {
  top: 9px;
  right: 9px;
  width: 9px;
  height: 1px;
  background: var(--accent-1);
}

.info-plate-slit-3::after {
  top: 5px;
  right: 13px;
  width: 1px;
  height: 9px;
  background: var(--accent-1);
}

.info-plate-img {
  position: absolute;
  width: 360px;
  height: 321px;
  max-width: none !important;
  top: -8px;
  pointer-events: none;
  user-select: none;
}

.info-plate-slit-1 .info-plate-img {
  left: -8px;
  filter: grayscale(1) contrast(1.12) brightness(0.96);
  mix-blend-mode: multiply;
  opacity: 0.88;
}

.info-plate-slit-2 .info-plate-img {
  left: -126px;
  filter: grayscale(1) invert(1) contrast(1.32) brightness(1.06);
  opacity: 0.92;
}

.info-plate-slit-3 .info-plate-img {
  left: -244px;
}

.info-plate-slit-tag {
  position: absolute;
  left: 7px;
  bottom: 6px;
  z-index: 2;
  font-size: 8.5px;
  font-weight: 500;
  letter-spacing: 0.14em;
  text-transform: uppercase;
  color: var(--ink-muted);
  pointer-events: none;
}

.info-plate-slit-2 .info-plate-slit-tag {
  color: rgba(244, 243, 236, 0.56);
}

.info-plate-slit-3 .info-plate-slit-tag {
  left: auto;
  right: 7px;
  text-align: right;
  color: var(--accent-1);
}

.info-plate-caption {
  margin-top: 22px;
  display: flex;
  align-items: center;
  justify-content: space-between;
  gap: 8px;
  font-size: 9.5px;
  letter-spacing: 0.12em;
  text-transform: uppercase;
  color: var(--ink-muted);
}

@media (prefers-reduced-motion: no-preference) {
  .info-plate-slit {
    transition: transform 520ms cubic-bezier(0.22, 1, 0.36, 1);
  }

  .info-plate-triptych:hover .info-plate-slit {
    transform: translateY(0);
  }
}

/* Curiosity peek: tilted crown and eye resting flush on the footer hairline */
.info-footer-peek {
  position: absolute;
  right: 36px;
  bottom: 0;
  width: 120px;
  height: 60px;
  overflow: hidden;
  pointer-events: none;
}

.info-footer-peek-img {
  position: absolute;
  width: 196px;
  height: 175px;
  max-width: none !important;
  left: -82px;
  top: 2px;
  user-select: none;
  transform: translateY(5px);
}

@media (prefers-reduced-motion: no-preference) {
  .info-footer-peek-img {
    transition: transform 420ms cubic-bezier(0.22, 1, 0.36, 1);
  }

  .info-shell:has(.info-footer:hover) .info-footer-peek-img {
    transform: translateY(-2px);
  }
}

@media (max-width: 860px) {
  .info-hero {
    grid-template-columns: minmax(0, 1fr);
    gap: 28px;
  }

  .info-plate-figure {
    justify-self: start;
    max-width: 100%;
  }
}

@media (max-width: 440px) {
  .info-plate-figure {
    width: 100%;
  }

  .info-plate-triptych {
    transform: scale(0.84);
    transform-origin: left top;
    margin-bottom: -34px;
  }

  .info-footer-peek {
    right: 20px;
  }
}

.info-kicker {
  display: inline-block;
  font-size: 11px;
  font-weight: 500;
  letter-spacing: 0.14em;
  text-transform: uppercase;
  color: var(--accent-1);
  margin-bottom: 10px;
}

.info-lead {
  margin: 14px 0 0 0;
  font-size: 15.5px;
  line-height: 1.55;
  color: var(--ink-soft);
  max-width: 62ch;
}

.info-section {
  border-top: 1px solid var(--rule);
  padding: 32px 0;
  display: grid;
  grid-template-columns: 230px minmax(0, 1fr);
  gap: 16px 40px;
  align-items: start;
}

@media (max-width: 768px) {
  .info-section {
    grid-template-columns: minmax(0, 1fr);
    gap: 14px;
  }
}

.info-section-num {
  display: block;
  font-size: 11px;
  font-weight: 500;
  letter-spacing: 0.14em;
  color: var(--accent-1);
  margin-bottom: 6px;
}

.info-section-title {
  font-family: var(--font-display);
  font-style: normal;
  font-weight: 400;
  font-size: 26px;
  line-height: 1.15;
  color: var(--ink);
  margin: 0;
}

.info-section-note {
  margin: 10px 0 0 0;
  font-size: 12.5px;
  line-height: 1.5;
  color: var(--ink-muted);
}

.info-copy {
  margin: 0 0 14px 0;
  font-size: 14.5px;
  line-height: 1.65;
  color: var(--ink-soft);
  max-width: 66ch;
}

.info-copy strong {
  color: var(--ink);
  font-weight: 500;
}

.info-copy code {
  font-family: ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, monospace;
  font-size: 0.88em;
  color: var(--ink);
  background: transparent;
  padding: 0;
}

.info-copy-muted {
  font-size: 13px;
  color: var(--ink-muted);
}

.info-bench-figure {
  margin: 20px 0 0 0;
  border: 1px solid var(--rule);
  background: var(--paper);
}

.info-bench-img {
  display: block;
  width: 100%;
  height: auto;
}

.info-link-row {
  display: flex;
  flex-wrap: wrap;
  gap: 12px 22px;
  margin-top: 20px;
}

.info-ext-link {
  font-size: 13px;
  font-weight: 500;
  color: var(--ink);
  text-decoration: none;
  border-bottom: 1px solid var(--rule-strong);
  padding-bottom: 2px;
  transition: color 140ms ease, border-color 140ms ease;
}

.info-ext-link:hover {
  color: var(--accent-1);
  border-bottom-color: var(--accent-1);
}

.info-meta-grid {
  display: grid;
  grid-template-columns: repeat(4, minmax(0, 1fr));
  gap: 16px 24px;
  margin: 22px 0 0 0;
  padding-top: 16px;
  border-top: 1px solid var(--rule);
}

@media (max-width: 900px) {
  .info-meta-grid {
    grid-template-columns: repeat(2, minmax(0, 1fr));
  }
}

@media (max-width: 640px) {
  .info-meta-grid {
    grid-template-columns: minmax(0, 1fr);
    gap: 12px;
  }
}

.info-meta-cell dt {
  font-size: 11px;
  font-weight: 500;
  letter-spacing: 0.12em;
  text-transform: uppercase;
  color: var(--ink-muted);
  margin-bottom: 4px;
}

.info-meta-cell dd {
  margin: 0;
  font-size: 14px;
  font-weight: 500;
  color: var(--ink);
}

.citation-list {
  list-style: none;
  margin: 0;
  padding: 0;
}

.citation-row {
  padding: 13px 0;
  border-bottom: 1px solid var(--rule);
}

.citation-row:first-child {
  padding-top: 0;
}

.citation-head {
  display: flex;
  flex-wrap: wrap;
  align-items: baseline;
  justify-content: space-between;
  gap: 6px 18px;
}

.citation-pkg-group {
  display: flex;
  flex-wrap: wrap;
  align-items: baseline;
  gap: 4px 12px;
}

.citation-pkg {
  font-family: var(--font-ui);
  font-size: 14px;
  font-weight: 600;
  color: var(--ink);
  background: transparent;
  padding: 0;
}

.citation-ver {
  font-size: 12px;
  font-weight: 500;
  color: var(--accent-1);
}

.citation-role {
  font-size: 12.5px;
  color: var(--ink-muted);
}

.citation-text {
  margin: 5px 0 0 0;
  font-size: 12.5px;
  line-height: 1.5;
  color: var(--ink-soft);
}

.info-r-credit {
  margin-top: 18px;
  margin-bottom: 0;
}

.info-footer {
  width: 100%;
  padding: 16px 36px 24px 36px;
  border-top: 1px solid var(--rule);
  display: flex;
  flex-wrap: wrap;
  align-items: center;
  justify-content: space-between;
  gap: 10px 24px;
  font-size: 12px;
  color: var(--ink-muted);
}

@media (prefers-reduced-motion: reduce) {
  *, *::before, *::after {
    transition: none !important;
  }
}
"

INTERACTION_JS <- "
$(document).on('keydown', '#bird_query', function(e) {
  if (e.key === 'Enter') {
    e.preventDefault();
    $('#search_btn').click();
  }
});

$(document).on('click', '.index-row', function(e) {
  if ($(e.target).closest('a').length > 0) return;
  var sid = $(this).data('subid');
  if (sid) {
    Shiny.setInputValue('index_row_click', { sub_id: String(sid), nonce: Math.random() });
    var mapEl = document.getElementById('mapStage');
    if (mapEl) mapEl.scrollIntoView({ behavior: 'smooth', block: 'center' });
  }
});

// Sliding flush bird photo aperture: oversized crop + clamped pointer click-and-drag pan
(function() {
  function initPhotoAperture(root) {
    var aperture = root.querySelector('.photo-aperture');
    var stage = root.querySelector('.photo-stage');
    var img = root.querySelector('.photo-pan-img');
    var closeBtn = root.querySelector('.photo-close-btn');
    var reopenBtn = root.querySelector('.photo-reopen-tab');
    if (!aperture || !stage || !img) return;
    if (aperture.dataset.bound === '1') return;
    aperture.dataset.bound = '1';

    var state = { drawW: 0, drawH: 0, portalW: 0, portalH: 0, tx: 0, ty: 0, dragging: false, startX: 0, startY: 0, baseTx: 0, baseTy: 0 };

    function clamp(val, min, max) {
      return Math.max(min, Math.min(max, val));
    }

    function applyTransform() {
      var minX = Math.min(0, state.portalW - state.drawW);
      var minY = Math.min(0, state.portalH - state.drawH);
      state.tx = clamp(state.tx, minX, 0);
      state.ty = clamp(state.ty, minY, 0);
      img.style.transform = 'translate3d(' + state.tx.toFixed(1) + 'px, ' + state.ty.toFixed(1) + 'px, 0)';
    }

    function layoutImage(center) {
      var natW = img.naturalWidth;
      var natH = img.naturalHeight;
      if (!natW || !natH) return;
      var rect = stage.getBoundingClientRect();
      if (!rect.width || !rect.height) return;
      state.portalW = rect.width;
      state.portalH = rect.height;

      // Keep the photo generously larger than the aperture for smooth click-and-drag panning
      var scale = Math.max((state.portalH * 1.12) / natH, (state.portalW * 1.55) / natW);
      state.drawW = natW * scale;
      state.drawH = natH * scale;
      img.style.width = state.drawW.toFixed(1) + 'px';
      img.style.height = state.drawH.toFixed(1) + 'px';

      if (center) {
        var fx = parseFloat(img.dataset.focusX);
        var fy = parseFloat(img.dataset.focusY);
        var hasEye = isFinite(fx) && isFinite(fy);
        if (!isFinite(fx)) fx = 0.5;
        if (!isFinite(fy)) fy = 0.5;
        // Align the bird's eye (or image center fallback) with the visible horizontal center of the port
        state.tx = -(state.drawW * fx - state.portalW * 0.42);
        state.ty = -(state.drawH * fy - state.portalH * (hasEye ? 0.44 : 0.5));
      }
      applyTransform();
      img.classList.add('is-ready');
    }

    if (img.complete && img.naturalWidth > 0) {
      layoutImage(true);
    } else {
      img.addEventListener('load', function() { layoutImage(true); });
    }

    // Trigger smooth slide-in from left after mount
    requestAnimationFrame(function() {
      requestAnimationFrame(function() {
        aperture.classList.add('is-open');
        aperture.setAttribute('aria-hidden', 'false');
      });
    });

    stage.addEventListener('pointerdown', function(e) {
      if (e.target.closest('button') || e.target.closest('a')) return;
      e.preventDefault();
      e.stopPropagation();
      state.dragging = true;
      state.startX = e.clientX;
      state.startY = e.clientY;
      state.baseTx = state.tx;
      state.baseTy = state.ty;
      img.classList.remove('is-centering');
      stage.classList.add('is-dragging');
      aperture.classList.add('has-dragged');
      try { stage.setPointerCapture(e.pointerId); } catch (_) {}
    });

    stage.addEventListener('pointermove', function(e) {
      if (!state.dragging) return;
      e.preventDefault();
      e.stopPropagation();
      state.tx = state.baseTx + (e.clientX - state.startX);
      state.ty = state.baseTy + (e.clientY - state.startY);
      applyTransform();
    });

    function endDrag(e) {
      if (!state.dragging) return;
      state.dragging = false;
      stage.classList.remove('is-dragging');
      try { stage.releasePointerCapture(e.pointerId); } catch (_) {}
    }

    stage.addEventListener('pointerup', endDrag);
    stage.addEventListener('pointercancel', endDrag);

    stage.addEventListener('dblclick', function(e) {
      if (e.target.closest('button') || e.target.closest('a')) return;
      img.classList.add('is-centering');
      layoutImage(true);
    });

    if (closeBtn) {
      closeBtn.addEventListener('click', function(e) {
        e.stopPropagation();
        aperture.classList.remove('is-open');
        aperture.setAttribute('aria-hidden', 'true');
        if (reopenBtn) {
          reopenBtn.classList.add('is-visible');
          reopenBtn.setAttribute('aria-hidden', 'false');
          reopenBtn.removeAttribute('tabindex');
        }
      });
    }

    if (reopenBtn) {
      reopenBtn.addEventListener('click', function(e) {
        e.stopPropagation();
        reopenBtn.classList.remove('is-visible');
        reopenBtn.setAttribute('aria-hidden', 'true');
        reopenBtn.setAttribute('tabindex', '-1');
        aperture.classList.add('is-open');
        aperture.setAttribute('aria-hidden', 'false');
        layoutImage(false);
      });
    }

    window.addEventListener('resize', function() {
      if (document.body.contains(aperture)) layoutImage(false);
    });
  }

  $(document).on('shiny:value', function(e) {
    if (e.name === 'photo_panel') {
      setTimeout(function() {
        var host = document.getElementById('photo_panel');
        if (host) initPhotoAperture(host);
      }, 20);
    }
  });

  if (window.Shiny && typeof Shiny.addCustomMessageHandler === 'function') {
    Shiny.addCustomMessageHandler('preload_species_photo', function(msg) {
      if (msg && msg.url) {
        var pre = new Image();
        pre.decoding = 'async';
        pre.src = msg.url;
      }
    });
  } else {
    $(document).on('shiny:connected', function() {
      Shiny.addCustomMessageHandler('preload_species_photo', function(msg) {
        if (msg && msg.url) {
          var pre = new Image();
          pre.decoding = 'async';
          pre.src = msg.url;
        }
      });
    });
  }
})();

// Report rendered map width so server-side fit_bounds/fly_to can pad cleanly around the 40% specimen photo
(function() {
  var lastWidth = 0;
  var resizeTimer = null;
  function reportMapWidth() {
    var el = document.getElementById('map') || document.getElementById('mapStage');
    if (!el || !window.Shiny || typeof Shiny.setInputValue !== 'function') return;
    var w = Math.round(el.getBoundingClientRect().width);
    if (w > 0 && w !== lastWidth) {
      lastWidth = w;
      Shiny.setInputValue('map_width', w);
    }
  }
  $(document).on('shiny:connected', function() {
    reportMapWidth();
  });
  window.addEventListener('resize', function() {
    clearTimeout(resizeTimer);
    resizeTimer = setTimeout(reportMapWidth, 150);
  });
})();

// Native modal <dialog> Info page open trigger + closedby fallback
(function() {
  $(document).on('click', '[data-open-info]', function(e) {
    e.preventDefault();
    var dlg = document.getElementById('info_dialog');
    if (dlg && typeof dlg.showModal === 'function' && !dlg.open) {
      dlg.showModal();
      dlg.scrollTop = 0;
    }
  });

  $(document).on('click', '[data-close-info]', function(e) {
    e.preventDefault();
    var dlg = document.getElementById('info_dialog');
    if (dlg && dlg.open) {
      dlg.close();
    }
  });

  if (!('closedBy' in HTMLDialogElement.prototype)) {
    var outside = function(e, dlg) {
      var r = dlg.getBoundingClientRect();
      return e.clientX < r.left || e.clientX > r.right || e.clientY < r.top || e.clientY > r.bottom;
    };
    var pressedOutside = false;
    document.addEventListener('pointerdown', function(e) {
      var dlg = document.getElementById('info_dialog');
      if (dlg && dlg.open) pressedOutside = outside(e, dlg);
    });
    document.addEventListener('pointerup', function(e) {
      var dlg = document.getElementById('info_dialog');
      if (dlg && dlg.open && pressedOutside && outside(e, dlg)) {
        dlg.close();
      }
      pressedOutside = false;
    });
  }
})();
"

ui <- page_fluid(
  theme = bs_theme(
    version = 5,
    bg = "#F4F3EC",
    fg = "#141413",
    primary = "#141413",
    secondary = "#C24127",
    base_font = font_collection("Avenir Next", font_google("DM Sans"), "sans-serif"),
    heading_font = font_collection("Cochin", font_google("Cormorant Infant"), "Georgia", "serif"),
    "bslib-enable-color-utilities" = FALSE
  ),
  tags$head(
    tags$title("eBird Atlas — 30-Day Sightings"),
    tags$style(HTML(APP_CSS)),
    tags$script(HTML(INTERACTION_JS))
  ),

  # Top perimeter hairline bar
  tags$header(
    class = "atlas-topbar",
    div(
      class = "topbar-left",
      div(
        class = "atlas-brand",
        tags$img(
          src = "atlas-bird.png",
          srcset = "atlas-bird-sm.webp 108w, atlas-bird.webp 819w",
          sizes = "27px",
          alt = "Hermit Thrush emblem",
          class = "atlas-logo",
          width = 819,
          height = 731,
          decoding = "async"
        ),
        span(class = "atlas-wordmark", "eBird Atlas")
      ),
      div(
        class = "search-inline",
        textInput(
          "bird_query",
          label = NULL,
          value = "Red-breasted Nuthatch",
          placeholder = "Search bird name or eBird ID"
        ),
        actionButton("search_btn", "Look up", class = "btn editorial-cta editorial-cta-secondary"),
        uiOutput("confirm_controls", class = "confirm-inline")
      )
    ),
    div(
      class = "topbar-right",
      div(
        class = "basemap-inline",
        span("Map:"),
        radioButtons(
          "basemap",
          label = NULL,
          choices = c("Positron" = "positron", "Minimal" = "positron-no-labels"),
          selected = "positron",
          inline = TRUE
        )
      ),
      span(style = "color: rgba(20, 20, 19, 0.25);", "|"),
      tags$a(href = "#indexSection", "Index"),
      span(style = "color: rgba(20, 20, 19, 0.25);", "|"),
      tags$button(
        id = "info_btn",
        type = "button",
        class = "topbar-nav-btn",
        `data-open-info` = "1",
        "Info"
      )
    )
  ),

  uiOutput("key_banner"),

  # Upper specimen bar: single-row species heading left + single-row controls right
  tags$section(
    class = "specimen-band",
    div(
      class = "specimen-left",
      uiOutput("specimen_header")
    ),
    div(
      class = "specimen-controls",
      div(
        class = "control-line",
        span(class = "base-state-lock", span(class = "base-sq"), "Georgia"),
        checkboxGroupInput(
          "adjacent_states",
          label = NULL,
          choices = ADJACENT_STATE_CHOICES,
          selected = character(0),
          inline = TRUE
        )
      ),
      span(class = "control-sep", `aria-hidden` = "true", "|"),
      div(
        class = "control-line",
        div(
          class = "window-line",
          radioButtons(
            "days",
            label = NULL,
            choices = DAY_WINDOW_CHOICES,
            selected = "7",
            inline = TRUE
          )
        ),
        span(class = "control-sep", `aria-hidden` = "true", "|"),
        checkboxInput("public_only", "Public hotspots only", value = FALSE)
      )
    )
  ),

  # Borderless WebGL MapLibre map floating directly on stark museum off-white
  tags$section(
    id = "mapStage",
    class = "map-stage",
    div(
      class = "map-frame",
      maplibreOutput("map", width = "100%", height = "100%"),
      uiOutput("photo_panel", class = "photo-rail-clip")
    )
  ),

  # On-demand checklist whisper strip (only visible after clicking a report)
  uiOutput("checklist_strip"),

  # Bottom perimeter telemetry rail
  tags$section(
    class = "telemetry-rail",
    uiOutput("telemetry_left"),
    div(
      class = "legend-strip",
      span(class = "legend-item", span(class = "legend-dot", style = "background:#C24127;"), "0–3 days"),
      span(class = "legend-item", span(class = "legend-dot", style = "background:#2F5B78;"), "4–14 days"),
      span(class = "legend-item", span(class = "legend-dot", style = "background:#8C897F;"), "15–30 days"),
      span(class = "legend-item", span(class = "legend-ring"), "Public hotspot")
    )
  ),

  # Below-the-fold editorial Report Index
  tags$section(
    id = "indexSection",
    class = "index-section",
    div(
      class = "index-header",
      div(
        tags$h2(class = "index-title", "Report Index"),
        tags$p(
          class = "index-sub",
          "Latest observation per unique location within the selected lookback window. Select any row to inspect it on the map."
        )
      ),
      div(
        class = "index-controls",
        textInput("index_filter", label = NULL, value = "", placeholder = "Filter locations..."),
        uiOutput("index_count")
      )
    ),
    uiOutput("report_index")
  ),

  tags$footer(
    class = "atlas-footer",
    span("eBird API v2 · 30-day maximum lookback · latest report per unique location"),
    div(
      style = "display:flex; flex-wrap:wrap; align-items:center; gap:14px;",
      span("Hover any point for report placard · click for links and observer notes"),
      span(style = "color: rgba(20, 20, 19, 0.25);", "|"),
      tags$button(
        id = "footer_info_btn",
        type = "button",
        class = "footer-link-btn",
        `data-open-info` = "1",
        "Info & Citations"
      )
    )
  ),

  # Full-page editorial Info modal (<dialog>) preserving live WebGL map state underneath
  build_info_dialog()
)

server <- function(input, output, session) {
  photo_req_seq <- 0L

  rv <- reactiveValues(
    candidates        = NULL,
    search_query      = NULL,
    confirmed_species = NULL,
    confirmed_regions = BASE_REGION,
    confirmed_days    = 7L,
    sightings         = NULL,
    species_photo     = NULL,
    photo_pending     = FALSE,
    selected_report   = NULL,
    checklist_detail  = NULL,
    checklist_error   = NULL
  )

  active_regions <- reactive({
    unique(c(BASE_REGION, input$adjacent_states))
  })

  active_days <- reactive({
    as.integer(input$days %||% 7L)
  })

  output$key_banner <- renderUI({
    if (!ebird_key_configured()) {
      div(
        class = "key-warning",
        tags$strong("Missing EBIRD_KEY: "),
        "Set EBIRD_KEY in ~/.Renviron locally or under Variables in Posit Connect Cloud."
      )
    }
  })

  run_taxonomy_lookup <- function(query_text) {
    q <- trimws(query_text)
    if (!nzchar(q)) return()

    if (!ebird_key_configured()) {
      showNotification("EBIRD_KEY is not configured.", type = "error", duration = 6)
      return()
    }

    withProgress(message = "Searching eBird taxonomy...", value = 0.4, {
      res <- tryCatch({
        tax <- fetch_taxonomy()
        setProgress(0.8)
        search_species(q, tax)
      }, error = function(e) {
        showNotification(paste("Taxonomy lookup failed:", conditionMessage(e)), type = "error", duration = 8)
        NULL
      })
    })

    if (!is.null(res)) {
      rv$candidates <- res
      rv$search_query <- q
      if (nrow(res) == 0) {
        showNotification(paste0("No eBird species matched '", q, "'."), type = "warning", duration = 5)
      }
    }
  }

  observeEvent(input$search_btn, {
    run_taxonomy_lookup(input$bird_query)
  })

  # Quick-try examples before first search
  observeEvent(input$try_rebnut, {
    updateTextInput(session, "bird_query", value = "Red-breasted Nuthatch")
    run_taxonomy_lookup("Red-breasted Nuthatch")
  })
  observeEvent(input$try_bnhnut, {
    updateTextInput(session, "bird_query", value = "Brown-headed Nuthatch")
    run_taxonomy_lookup("Brown-headed Nuthatch")
  })
  observeEvent(input$try_paibun, {
    updateTextInput(session, "bird_query", value = "Painted Bunting")
    run_taxonomy_lookup("Painted Bunting")
  })

  selected_candidate <- reactive({
    cands <- rv$candidates
    req(cands, nrow(cands) > 0)
    code <- input$candidate_code
    if (is.null(code) || !code %in% cands$species_code) {
      cands[1, , drop = FALSE]
    } else {
      cands[cands$species_code == code, , drop = FALSE][1, , drop = FALSE]
    }
  })

  # Inline species match selector + confirm button right beside Find in the topbar
  output$confirm_controls <- renderUI({
    cands <- rv$candidates
    if (is.null(cands) || nrow(cands) == 0) return(NULL)

    cand <- selected_candidate()
    days_n <- active_days()
    is_loaded <- !is.null(rv$confirmed_species) &&
      identical(rv$confirmed_species$species_code, cand$species_code) &&
      identical(as.integer(rv$confirmed_days), days_n)

    choices <- setNames(
      cands$species_code,
      paste0(cands$common_name, " (", cands$species_code, ")")
    )

    tagList(
      if (nrow(cands) > 1) {
        div(
          class = "candidate-select-wrap",
          selectInput(
            "candidate_code",
            label = NULL,
            choices = choices,
            selected = cand$species_code
          )
        )
      },
      actionButton(
        "confirm_btn",
        label = if (is_loaded) {
          paste0("Plotted · ", days_n, "d")
        } else {
          "Plot sightings"
        },
        class = paste("btn editorial-cta", if (is_loaded) "is-confirmed" else "")
      )
    )
  })
  outputOptions(output, "confirm_controls", suspendWhenHidden = FALSE)

  # Single-row upper-left specimen title & eBird ID
  output$specimen_header <- renderUI({
    cands <- rv$candidates
    if (is.null(cands)) {
      return(div(
        class = "specimen-title-row",
        tags$h1(class = "specimen-title", "Georgia Bird Sightings"),
        div(
          class = "quick-examples",
          span("Try:"),
          actionButton("try_rebnut", "Red-breasted Nuthatch", class = "btn quick-example-btn"),
          span("·"),
          actionButton("try_bnhnut", "Brown-headed Nuthatch", class = "btn quick-example-btn"),
          span("·"),
          actionButton("try_paibun", "Painted Bunting", class = "btn quick-example-btn")
        )
      ))
    }

    if (nrow(cands) == 0) {
      return(div(
        class = "specimen-title-row",
        tags$h1(class = "specimen-title", "No matching species"),
        span(class = "specimen-family", paste0("No matches for \"", rv$search_query, "\""))
      ))
    }

    cand <- selected_candidate()
    div(
      class = "specimen-title-row",
      tags$h1(class = "specimen-title", cand$common_name),
      span(
        class = "specimen-id",
        span(class = "specimen-id-label", "ID"),
        cand$species_code
      )
    )
  })

  # Shared loader for Georgia + any checked adjacent states (cached per region).
  # Runs eBird region requests and iNaturalist photo lookup in parallel when the species changes,
  # flushes map markers immediately, and finalizes eye-alignment framing on a second flush.
  load_sightings_for_regions <- function(cand, regions, lookback_days) {
    region_labels <- paste(sub("^US-", "", regions), collapse = ", ")
    species_changed <- is.null(rv$confirmed_species) ||
      !identical(rv$confirmed_species$species_code, cand$species_code)

    withProgress(
      message = paste0("Loading ", lookback_days, "-day reports for ", cand$common_name, " (", region_labels, ")..."),
      value = 0.5,
      {
        loaded <- tryCatch(
          fetch_sightings_and_photo(
            species_code         = cand$species_code,
            sci_name             = cand$sci_name,
            common_name          = cand$common_name,
            regions              = regions,
            days                 = lookback_days,
            fetch_photo          = species_changed,
            defer_photo_finalize = species_changed
          ),
          error = function(e) {
            showNotification(paste("eBird sightings error:", conditionMessage(e)), type = "error", duration = 8)
            NULL
          }
        )
      }
    )

    if (!is.null(loaded)) {
      df <- loaded$sightings
      rv$confirmed_species <- cand
      rv$confirmed_regions <- regions
      rv$confirmed_days    <- lookback_days
      rv$sightings         <- df
      rv$selected_report   <- NULL
      rv$checklist_detail  <- NULL
      rv$checklist_error   <- NULL

      if (species_changed) {
        photo_req_seq <<- photo_req_seq + 1L
        req_id <- photo_req_seq

        if (isTRUE(loaded$photo_ready)) {
          rv$photo_pending <- FALSE
          rv$species_photo <- loaded$photo
        } else {
          inat_hit <- loaded$pending_inat_hit
          had_preview <- !is.null(inat_hit)
          rv$species_photo <- NULL
          rv$photo_pending <- had_preview

          if (had_preview && nzchar(inat_hit$photo$url %||% "") && !inherits(session, "MockShinySession")) {
            session$sendCustomMessage("preload_species_photo", list(url = inat_hit$photo$url))
          }

          finish_photo <- function() {
            if (is.function(session$isClosed) && isTRUE(session$isClosed())) return()
            resolved <- tryCatch(
              resolve_species_photo_hit(inat_hit, cand$sci_name, cand$common_name),
              error = function(e) NULL
            )
            if (!identical(req_id, photo_req_seq)) return()
            rv$photo_pending <- FALSE
            rv$species_photo <- resolved

            if (!had_preview && !is.null(resolved)) {
              pts <- isolate(filtered_sf())
              if (!is.null(pts) && nrow(pts) > 0) {
                pad <- map_fit_padding(has_photo = TRUE)
                proxy <- maplibre_proxy("map")
                if (nrow(pts) == 1) {
                  proxy |> fly_to(center = c(pts$lng[1], pts$lat[1]), zoom = 11, padding = pad)
                } else {
                  proxy |> fit_bounds(pts, padding = pad, maxZoom = 12, animate = TRUE)
                }
              }
            }
          }

          session$onFlushed(function() {
            if (inherits(session, "MockShinySession")) {
              finish_photo()
              session$flushReact()
            } else {
              later::later(finish_photo, delay = 0)
            }
          }, once = TRUE)
        }
      }

      if (nrow(df) == 0) {
        showNotification(
          paste0("No ", cand$common_name, " reports in ", region_labels, " over the last ", lookback_days, " days."),
          type = "message",
          duration = 6
        )
      }
    }
  }

  observeEvent(input$confirm_btn, {
    cand <- selected_candidate()
    load_sightings_for_regions(cand, active_regions(), active_days())
  })

  # Live update when toggling adjacent states or lookback window after confirmation
  observeEvent(list(input$adjacent_states, input$days), {
    req(rv$confirmed_species)
    load_sightings_for_regions(rv$confirmed_species, active_regions(), active_days())
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  filtered_sightings <- reactive({
    df <- rv$sightings
    if (is.null(df)) return(NULL)
    if (isTRUE(input$public_only)) {
      df <- df |> filter(!location_private)
    }
    df
  })

  filtered_sf <- reactive({
    df <- filtered_sightings()
    if (is.null(df) || nrow(df) == 0) return(NULL)
    st_as_sf(df, coords = c("lng", "lat"), crs = 4326, remove = FALSE)
  })

  # Attach WebGL sightings circle layer
  add_sightings_layer <- function(m, pts_sf) {
    m |>
      add_circle_layer(
        id = "sightings",
        source = pts_sf,
        circle_color = get_column("marker_color"),
        circle_radius = get_column("marker_radius"),
        circle_opacity = 0.92,
        circle_stroke_color = get_column("stroke_color"),
        circle_stroke_width = get_column("stroke_width"),
        circle_stroke_opacity = 0.92,
        tooltip = "tooltip_html",
        tooltip_style = CARD_TOOLTIP_STYLE,
        popup = "popup_html",
        popup_style = CARD_POPUP_STYLE,
        hover_options = list(
          circle_radius = 12.5,
          circle_stroke_width = 2.4,
          circle_stroke_color = "#141413"
        )
      )
  }

  # Asymmetric padding reserves the left ~36% for the specimen photo so plotted points
  # automatically center inside the clear right side of the map on any screen width.
  map_fit_padding <- function(has_photo = !is.null(isolate(rv$species_photo)) || isTRUE(isolate(rv$photo_pending))) {
    raw_w <- tryCatch(
      isolate(input$map_width) %||%
        if (!inherits(session, "MockShinySession")) isolate(session$clientData$output_map_width) else NULL,
      error = function(e) NULL
    )
    map_w <- suppressWarnings(as.numeric(raw_w))
    if (length(map_w) != 1L || is.na(map_w) || map_w <= 0) {
      map_w <- 1200
    }
    edge_y <- if (map_w < 640) 36L else 55L
    edge_r <- if (map_w < 640) 28L else 65L
    left_pad <- if (isTRUE(has_photo)) {
      max(edge_r, as.integer(round(map_w * 0.36)))
    } else {
      edge_r
    }
    list(top = edge_y, bottom = edge_y, right = edge_r, left = left_pad)
  }

  output$map <- renderMaplibre({
    style_name <- input$basemap %||% "positron"
    m <- maplibre(
      style = carto_style(style_name),
      center = c(-85.2, 32.84),
      zoom = 6.3,
      projection = "mercator"
    ) |>
      add_navigation_control(position = "top-right", show_compass = FALSE) |>
      add_fullscreen_control(position = "top-right") |>
      add_scale_control(position = "bottom-right", unit = "imperial")

    pts <- isolate(filtered_sf())
    if (!is.null(pts) && nrow(pts) > 0) {
      pad <- map_fit_padding()
      m <- add_sightings_layer(m, pts)
      if (nrow(pts) == 1) {
        m <- m |> fly_to(center = c(pts$lng[1], pts$lat[1]), zoom = 11, padding = pad)
      } else {
        m <- m |> fit_bounds(pts, padding = pad, maxZoom = 12, animate = FALSE)
      }
    }
    m
  })

  observeEvent(list(rv$sightings, input$public_only), {
    pts <- filtered_sf()
    proxy <- maplibre_proxy("map") |>
      clear_layer("sightings")

    if (is.null(pts) || nrow(pts) == 0) return()

    pad <- map_fit_padding()
    proxy <- add_sightings_layer(proxy, pts)
    if (nrow(pts) == 1) {
      proxy |> fly_to(center = c(pts$lng[1], pts$lat[1]), zoom = 11, padding = pad)
    } else {
      proxy |> fit_bounds(pts, padding = pad, maxZoom = 12, animate = TRUE)
    }
  }, ignoreInit = TRUE)

  # On-demand checklist detail loader when clicking a map marker or index row
  load_checklist_inspector <- function(sub_id, loc_name, state_abbr, sp_code) {
    rv$selected_report <- list(sub_id = sub_id, loc_name = loc_name, state_abbr = state_abbr)
    rv$checklist_detail <- NULL
    rv$checklist_error <- NULL

    res <- tryCatch(
      fetch_checklist_details(sub_id, sp_code),
      error = function(e) {
        rv$checklist_error <- conditionMessage(e)
        NULL
      }
    )
    rv$checklist_detail <- res
  }

  observeEvent(input$map_feature_click, {
    click <- input$map_feature_click
    req(click, identical(click$layer, "sightings"), !is.null(click$properties$sub_id))
    load_checklist_inspector(
      sub_id     = as.character(click$properties$sub_id),
      loc_name   = as.character(click$properties$loc_name),
      state_abbr = as.character(click$properties$state_abbr %||% ""),
      sp_code    = as.character(click$properties$species_code)
    )
  })

  observeEvent(input$clear_note_btn, {
    rv$selected_report <- NULL
    rv$checklist_detail <- NULL
    rv$checklist_error <- NULL
  })

  output$checklist_strip <- renderUI({
    sel <- rv$selected_report
    if (is.null(sel)) return(NULL)

    det <- rv$checklist_detail
    if (!is.null(rv$checklist_error)) {
      return(tags$section(
        class = "note-strip",
        div(
          class = "note-strip-head",
          span(style = "color:#C24127;", paste("Could not load checklist details:", rv$checklist_error)),
          actionButton("clear_note_btn", "Close", class = "btn quiet-link-btn")
        )
      ))
    }

    if (is.null(det)) return(NULL)

    effort_parts <- c(
      det$protocol,
      if (!is.na(det$duration_min)) paste0(det$duration_min, " min"),
      if (!is.na(det$distance_mi) && det$distance_mi > 0) paste0(det$distance_mi, " mi"),
      paste0(det$num_species, " species")
    )

    notes_parts <- c(
      if (!is.null(det$species_comments)) paste0("Species note: ", det$species_comments),
      if (!is.null(det$checklist_comments)) paste0("Checklist note: ", det$checklist_comments)
    )
    note_copy <- if (length(notes_parts) > 0) {
      paste(notes_parts, collapse = " — ")
    } else {
      "No written species or checklist comments recorded on this report."
    }

    tags$section(
      class = "note-strip",
      div(
        class = "note-strip-head",
        div(
          class = "note-strip-meta",
          span(class = "note-tag", "Selected report"),
          span(style = "font-weight:500; color:#141413;", paste0(sel$loc_name, if (nzchar(sel$state_abbr)) paste0(" (", sel$state_abbr, ")") else "")),
          span(style = "color:#4F4D47;", paste0("Observer: ", det$observer)),
          span(style = "color:#86837A;", paste(effort_parts, collapse = " · "))
        ),
        actionButton("clear_note_btn", "Close", class = "btn quiet-link-btn")
      ),
      tags$p(class = "note-body", note_copy)
    )
  })

  # Sliding flush vertical specimen photo aperture on the left edge of the map
  output$photo_panel <- renderUI({
    photo <- rv$species_photo
    sp <- rv$confirmed_species
    if (is.null(photo) || is.null(sp)) return(NULL)

    credit_el <- if (nzchar(photo$source_url %||% "")) {
      tags$a(
        href = photo$source_url,
        target = "_blank",
        rel = "noopener noreferrer",
        class = "photo-credit-link",
        photo$attribution
      )
    } else {
      span(photo$attribution)
    }

    tagList(
      div(
        class = "photo-aperture",
        `data-species` = sp$species_code,
        tags$button(
          type = "button",
          class = "photo-close-btn",
          title = "Hide specimen photo",
          `aria-label` = "Hide specimen photo",
          HTML("&times;")
        ),
        div(
          class = "photo-stage",
          title = "Drag to explore · double-click to recenter",
          tags$img(
            src = photo$url,
            alt = paste(sp$common_name, "photograph"),
            class = "photo-pan-img",
            draggable = "false",
            `data-focus-x` = if (!is.null(photo$focus_x)) sprintf("%.4f", photo$focus_x) else NULL,
            `data-focus-y` = if (!is.null(photo$focus_y)) sprintf("%.4f", photo$focus_y) else NULL
          )
        ),
        div(
          class = "photo-caption",
          span(class = "photo-caption-sci", sp$sci_name),
          span(class = "photo-drag-hint", "Drag to inspect"),
          credit_el
        )
      ),
      tags$button(
        type = "button",
        class = "photo-reopen-tab",
        title = "Show specimen photo",
        `aria-hidden` = "true",
        tabindex = "-1",
        "Photo"
      )
    )
  })

  # Bottom perimeter telemetry rail text (carries scientific name & taxonomy out of the top chrome)
  output$telemetry_left <- renderUI({
    sp <- rv$confirmed_species
    df <- filtered_sightings()
    if (is.null(sp) || is.null(df)) {
      cands <- rv$candidates
      if (!is.null(cands) && nrow(cands) > 0) {
        cand <- selected_candidate()
        tax_meta <- paste(na.omit(c(cand$order, cand$family)), collapse = " · ")
        return(span(
          span(class = "telemetry-sci", cand$sci_name),
          if (nzchar(tax_meta)) paste0(" · ", tax_meta) else "",
          " · ready to plot"
        ))
      }
      return(span("Georgia · look up a species to plot sightings"))
    }

    tax_meta <- paste(na.omit(c(sp$order, sp$family)), collapse = " · ")
    regions_str <- paste(
      ifelse(rv$confirmed_regions == "US-GA", "Georgia", sub("^US-", "", rv$confirmed_regions)),
      collapse = ", "
    )
    n_locs <- nrow(df)
    n_birds <- sum(df$how_many, na.rm = TRUE)
    has_x <- any(is.na(df$how_many))
    n_pub <- sum(!df$location_private)
    latest <- if (n_locs > 0) df$recency_label[1] else "none"

    span(
      span(class = "telemetry-sci", sp$sci_name),
      if (nzchar(tax_meta)) paste0(" · ", tax_meta) else "",
      paste0(
        " · ", regions_str, " · ",
        n_locs, ifelse(n_locs == 1, " location", " locations"), " · ",
        n_birds, if (has_x) "+" else "", " birds · ",
        n_pub, ifelse(n_pub == 1, " public hotspot", " public hotspots"), " · ",
        "latest ", latest
      )
    )
  })

  # Filtered index rows
  index_filtered_df <- reactive({
    df <- filtered_sightings()
    if (is.null(df) || nrow(df) == 0) return(df)
    q <- trimws(input$index_filter %||% "")
    if (!nzchar(q)) return(df)
    df |>
      filter(
        grepl(q, loc_name, ignore.case = TRUE) |
        grepl(q, state_abbr, ignore.case = TRUE) |
        grepl(q, location_type, ignore.case = TRUE)
      )
  })

  output$index_count <- renderUI({
    df <- index_filtered_df()
    n <- if (is.null(df)) 0L else nrow(df)
    span(style = "font-size:12px; color:#86837A; white-space:nowrap;", paste0(n, ifelse(n == 1, " entry", " entries")))
  })

  output$report_index <- renderUI({
    df <- index_filtered_df()
    if (is.null(rv$confirmed_species)) {
      return(div(class = "index-empty", "Look up a bird species above and plot its sightings to populate the report index."))
    }
    if (is.null(df) || nrow(df) == 0) {
      return(div(class = "index-empty", "No matching reports for the current region and filter settings."))
    }

    rows <- lapply(seq_len(nrow(df)), function(i) {
      r <- df[i, , drop = FALSE]
      div(
        class = "index-row",
        `data-subid` = r$sub_id,
        div(class = "index-loc", r$loc_name),
        div(
          class = "index-meta",
          span(class = "index-state", r$state_abbr),
          span(r$location_type),
          span(r$count_label),
          span(style = paste0("color:", r$marker_color, "; font-weight:500;"), r$obs_date_label),
          tags$a(
            href = r$checklist_url,
            target = "_blank",
            rel = "noopener noreferrer",
            class = "index-ext",
            "Checklist ↗"
          )
        )
      )
    })

    tagList(rows)
  })

  observeEvent(input$index_row_click, {
    df <- filtered_sightings()
    sid <- input$index_row_click$sub_id
    req(df, !is.null(sid))
    match_row <- df |> filter(sub_id == sid) |> slice_head(n = 1)
    req(nrow(match_row) == 1)

    maplibre_proxy("map") |>
      fly_to(center = c(match_row$lng[1], match_row$lat[1]), zoom = 12, padding = map_fit_padding())

    load_checklist_inspector(
      sub_id     = match_row$sub_id[1],
      loc_name   = match_row$loc_name[1],
      state_abbr = match_row$state_abbr[1],
      sp_code    = match_row$species_code[1]
    )
  })
}

shinyApp(
  ui,
  server,
  onStart = function() {
    if (!identical(Sys.getenv("TESTTHAT"), "true") && ebird_key_configured()) {
      later::later(warm_taxonomy_cache, delay = 0.05)
    }
  }
)
