/**
 * Shows the signature of each linked constant on hover. Module pages list each signature once, in a
 * JSON table, and links refer to it by position in their `data-sig` attribute.
 */
const table = document.getElementById("signature-table");
if (table) {
  const signatures = JSON.parse(table.textContent);
  for (const link of document.querySelectorAll("a[data-sig]")) {
    const signature = signatures[Number(link.dataset.sig)];
    if (signature !== undefined && !link.title) link.title = signature;
  }
}
