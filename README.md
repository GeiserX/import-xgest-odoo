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

## Support this project

Some links below are referral links — using them supports this project at no extra cost to you.

- [Hostinger VPS](https://www.hostinger.com/vps-hosting?REFERRALCODE=ZETQINFOOMAB): up to 20% off your first 12+ month plan (new customers), for a Linux VPS to host Odoo after the migration.
- [Railway](https://railway.com?referralCode=QfZlHJ): $20 credit when you upgrade to a paid plan, for running Odoo and its PostgreSQL database as managed services.

Every GeiserX discount and way to help is on [geiserx.github.io/referrals](https://geiserx.github.io/referrals/).

[CashPilot](https://github.com/GeiserX/CashPilot) is a self-hosted dashboard that runs passive-income apps on hardware you already have. What it earns depends on your country, ISP and hardware. Its sign-up links are referral links that also support these projects.

A star on GitHub helps other people find the project. You can also back the work on [GitHub Sponsors](https://github.com/sponsors/geiserx) or [Buy Me a Coffee](https://www.buymeacoffee.com/geiser).

## License

[GPL-3.0-or-later](LICENSE)
