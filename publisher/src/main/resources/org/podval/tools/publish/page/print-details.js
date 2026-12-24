/**
 * Open folded admonitions, year-index sections, and collection-gap disclosures
 * for print and PDF. Backlinks and header settings stay closed.
 * Invoked by Playwright page.evaluate and by siteSettings.js beforeprint.
 */
function printDetailNodes() {
  return document.querySelectorAll('details.admonition, .year-index details, details.collection-gap');
}

function expandPrintDetails() {
  printDetailNodes().forEach((el) => {
    if (!el.open) {
      el.setAttribute('data-print-was-closed', '');
      el.open = true;
    }
  });
}

function restorePrintDetails() {
  document.querySelectorAll('details[data-print-was-closed]').forEach((el) => {
    el.open = false;
    el.removeAttribute('data-print-was-closed');
  });
}
