// @ts-check
/// <reference path="types-dnscontrol.d.ts" />

var REG_HOSTINGDE = NewRegistrar("hostingde_primary");
var DNS_HOSTINGDE = NewDnsProvider("hostingde_primary");

var GITHUB_USER = "kmein";
var makanek = "88.99.83.173";
var ful = "130.61.217.114";

/**
 * Helper to generate GitHub Pages apex IP records and an optional CNAME.
 * @param {string} [subdomain] - Optional subdomain for CNAME (defaults to "www", pass null/false to disable)
 */
function GITHUB_PAGES(subdomain) {
  if (subdomain === undefined) {
    subdomain = "www";
  }

  return [
    A("@", "185.199.108.153"),
    A("@", "185.199.109.153"),
    A("@", "185.199.110.153"),
    A("@", "185.199.111.153"),
    AAAA("@", "2606:50c0:8000::153"),
    AAAA("@", "2606:50c0:8001::153"),
    AAAA("@", "2606:50c0:8002::153"),
    AAAA("@", "2606:50c0:8003::153"),
    CNAME(subdomain, GITHUB_USER + ".github.io."),
  ];
}

/** no mail is sent from or received at this domain: receivers should refuse forgeries */
function NO_MAIL() {
  return [
    MX("@", 0, "."),
    TXT("@", "v=spf1 -all"),
    TXT("_dmarc", "v=DMARC1; p=reject"),
  ];
}

D(
  "irideszenz.de",
  REG_HOSTINGDE,
  DnsProvider(DNS_HOSTINGDE),
  DefaultTTL(600),
  GITHUB_PAGES(),
  NO_MAIL(),
  TXT("_github-pages-challenge-kmein", "65f3a2d7e132351f46d3778ddfebb9"),
);

D(
  "kieranmeinhardt.de",
  REG_HOSTINGDE,
  DnsProvider(DNS_HOSTINGDE),
  DefaultTTL(86400),
  GITHUB_PAGES(),
  NO_MAIL(),
  TXT(
    "@",
    "google-site-verification=fsDy9oQ697HHALdnyTZ0A6Xqohp_bpcorHQ9re4_w2g",
  ),
  TXT("_github-pages-challenge-kmein", "7c78fb4be8127c646af5ad1b4c5d73"),
);

D(
  "kmein.de",
  REG_HOSTINGDE,
  DnsProvider(DNS_HOSTINGDE),
  DefaultTTL(600),
  NO_MAIL(),
  A("@", ful, TTL(86400)),
  A("iching", ful),
  A("matomo", ful),
  A("names", ful),
  A("pad", ful),
  A("pocket", ful),
  A("pr", ful),
  A("pun-sort", ful),
  A("radio", ful),
  A("read", ful),
  A("scrabble", ful, TTL(86400)),
  A("tarot", ful),
  A("alertmanager", makanek),
  A("code", makanek),
  A("feed", makanek),
  A("files", makanek),
  A("ledger", makanek, TTL(86400)),
  A("prometheus", makanek),
  A("private.code", makanek),
  A("share", makanek),
  A("www", makanek),
);

D(
  "ptoros.de",
  REG_HOSTINGDE,
  DnsProvider(DNS_HOSTINGDE),
  DefaultTTL(86400),
  GITHUB_PAGES(),
  NO_MAIL(),
  TXT(
    "_github-pages-challenge-PTOROS-Verlag",
    "8a15110da6560d89c756777335a38d",
  ),
);

D(
  "schilfpalast.de",
  REG_HOSTINGDE,
  DnsProvider(DNS_HOSTINGDE),
  DefaultTTL(86400),
  GITHUB_PAGES(),
  NO_MAIL(),
  TXT(
    "@",
    "google-site-verification=FDQzjnqLsMaOajiy8IlAbWC7ARXJrvqEOhHcA2DiHNc",
  ),
  TXT(
    "@",
    "google-site-verification=Y9tNPaP6VcKZXq6R-a3G3_An1R680AxO0bqBUAymZIA",
  ),
  TXT("_github-pages-challenge-kmein", "f74c53fedcf6da2841ef63bb00b9e1"),
);

D(
  "xn--kiern-0qa.de",
  REG_HOSTINGDE,
  DnsProvider(DNS_HOSTINGDE),
  DefaultTTL(600),
  NO_MAIL(),
  A("@", ful),
  CNAME("logotheca", GITHUB_USER + ".github.io."),
  A("meteora", ful),
  TXT(
    "@",
    "google-site-verification=uoey13jSjqFvRljDsQF5bn6x_DI2r80jS2bZc1cVvXU",
  ),
  TXT("_github-pages-challenge-kmein", "91fab1c8b63c92512006ecbb7a2c7f"),
);
