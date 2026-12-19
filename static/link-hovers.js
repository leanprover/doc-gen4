/**
 * Shows the signature of a declaration when the reader hovers over a link to it.
 *
 * This is the `DOCGEN_LINK_HOVERS=fetch` mode: instead of repeating each target's signature in a
 * `title` attribute on every link, the target's page is fetched on hover, and the header of the
 * linked declaration is shown in a tooltip. Only links to pages of this site are handled; links to
 * other sites, such as a dependency's documentation, are left alone. Without JavaScript, links
 * simply have no hover text.
 */

const HOVER_DELAY_MS = 300;

/** Fetched pages, by URL without the fragment: a promise of the parsed document, or of null. */
const pages = new Map();

/** The tooltip element, created on first use. */
let tooltip = null;

/** The link that the pending or shown tooltip belongs to. */
let currentLink = null;
let timer = null;

/**
 * The URL of the page and the declaration that a link points to, or null if it is not a link to a
 * declaration on this site.
 */
function declarationTarget(link) {
  if (link.hasAttribute("title")) return null;
  // The declaration's own name in its header links to itself.
  if (link.closest(".decl_name, nav, header")) return null;
  let url;
  try {
    url = new URL(link.href, document.baseURI);
  } catch {
    return null;
  }
  if (url.origin !== window.location.origin || !url.hash || !url.pathname.endsWith(".html")) {
    return null;
  }
  const id = decodeURIComponent(url.hash.slice(1));
  url.hash = "";
  return { page: url.href, id };
}

/** Fetches and parses a page, once. */
function fetchPage(page) {
  if (!pages.has(page)) {
    pages.set(page, fetch(page)
      .then((response) => (response.ok ? response.text() : null))
      .then((text) => (text === null ? null : new DOMParser().parseFromString(text, "text/html")))
      .catch(() => null));
  }
  return pages.get(page);
}

/** The signature of the declaration with the given id in a fetched page, as plain text. */
function signatureIn(doc, id) {
  const target = doc.getElementById(id);
  if (!target) return null;
  // A declaration has a header; a structure field or a constructor carries its signature itself.
  const header = target.querySelector(".decl_header") ??
    target.querySelector(".structure_field_info") ?? target;
  const copy = header.cloneNode(true);
  for (const extra of copy.querySelectorAll(
    ".decl_kind, .gh_link, .attributes, .inductive_ctor_doc, .structure_field_doc, p, details, ul")) {
    extra.remove();
  }
  // The type is a block of its own in the header, with no whitespace before it.
  for (const block of copy.querySelectorAll("div")) block.before(" ");
  const text = copy.textContent.replace(/\s+/g, " ").trim();
  return text.length > 0 ? text : null;
}

function showTooltip(link, text) {
  if (!tooltip) {
    tooltip = document.createElement("div");
    tooltip.className = "link_hover";
    tooltip.setAttribute("role", "tooltip");
    document.body.appendChild(tooltip);
  }
  tooltip.textContent = text;
  tooltip.style.display = "block";
  const rect = link.getBoundingClientRect();
  const width = tooltip.offsetWidth;
  const left = Math.max(4, Math.min(rect.left + window.scrollX,
    window.scrollX + document.documentElement.clientWidth - width - 4));
  let top = rect.bottom + window.scrollY + 4;
  // Show it above the link if there is no room below.
  if (rect.bottom + tooltip.offsetHeight + 4 > document.documentElement.clientHeight) {
    top = rect.top + window.scrollY - tooltip.offsetHeight - 4;
  }
  tooltip.style.left = `${left}px`;
  tooltip.style.top = `${top}px`;
}

function hideTooltip() {
  clearTimeout(timer);
  timer = null;
  currentLink = null;
  if (tooltip) tooltip.style.display = "none";
}

document.addEventListener("mouseover", (event) => {
  const link = event.target.closest?.("a[href]");
  if (!link || link === currentLink) return;
  hideTooltip();
  const target = declarationTarget(link);
  if (!target) return;
  currentLink = link;
  timer = setTimeout(async () => {
    const doc = await fetchPage(target.page);
    if (currentLink !== link || !doc) return;
    const text = signatureIn(doc, target.id);
    if (text) showTooltip(link, text);
  }, HOVER_DELAY_MS);
});

document.addEventListener("mouseout", (event) => {
  const link = event.target.closest?.("a[href]");
  if (link && link === currentLink && !link.contains(event.relatedTarget)) hideTooltip();
});

document.addEventListener("scroll", hideTooltip, { passive: true });
