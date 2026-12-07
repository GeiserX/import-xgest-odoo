<p align="center"><img src="docs/images/banner.svg" alt="import-xgest-odoo" width="900"/></p>

<h1 align="center">import-xgest-odoo</h1>

<p align="center">
  <a href="LICENSE"><img src="https://img.shields.io/github/license/GeiserX/import-xgest-odoo" alt="License"/></a>
</p>

<p align="center"><strong>Migration scripts between Xgest and Odoo ERPs</strong></p>

---

R and Python scripts that export customers, suppliers, articles and helpdesk tickets from the Xgest ERP (MySQL) as CSV files ready for Odoo.

## Quick start

Each R script reads one kind of Xgest record (customers, suppliers, or articles and stock) and writes it as CSV for Odoo. You need R with `RMySQL`, `BBmisc` and `stringr`, and MySQL access to the Xgest database. Set the `dbConnect()` host, user and password at the top of the script you need and the output path at its end, then:

```bash
Rscript ClientesSAF14.R
```

[`calcIBAN.py`](calcIBAN.py) (Python 2) computes Spanish IBANs; [`tickets/importTickets.R`](tickets/importTickets.R) converts a Web Help Desk ticket export.

## Useful tools & discounts

If you are choosing where Odoo runs after the migration, these pair well with import-xgest-odoo:

- **[Hostinger VPS](https://www.hostinger.com/vps-hosting?REFERRALCODE=ZETQINFOOMAB)** — a Linux VPS to host Odoo after the migration; **up to 20% off** your first 12+ month plan (new customers, code `ZETQINFOOMAB`).
- **[Railway](https://railway.com?referralCode=QfZlHJ)** — run Odoo and its PostgreSQL database as managed services; **$20 credit** when you upgrade to a paid plan.
- **[CashPilot](https://github.com/GeiserX/CashPilot)** — another project by the same author: a self-hosted dashboard that puts idle homelab hardware to work.
- More tools and discounts across GeiserX projects: **[geiserx.github.io/referrals](https://geiserx.github.io/referrals/)**.

<sub>Some links above may be affiliate links — if you use them, the author may earn a small commission at no extra cost to you, which helps keep this project maintained. Direct support: [GitHub Sponsors](https://github.com/sponsors/geiserx) · [Buy Me a Coffee](https://www.buymeacoffee.com/geiser).</sub>

## License

[GPL-3.0-or-later](LICENSE)
