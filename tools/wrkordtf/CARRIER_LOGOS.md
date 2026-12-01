# Carrier logos

Trademarks of their owners, used to identify the shipping carrier on an order.
Downloaded 2026-11-30 from Wikimedia Commons (original SVG files):

| File | Commons file | Used for SHIPVIA |
|---|---|---|
| ups.svg | File:UPS_Logo_Shield_2017.svg | UP |
| fedex.svg | File:FedEx_Corporation_-_2016_Logo.svg, viewBox cropped to the FedEx wordmark (drops the "Corporation" line) | FX |
| dhl.svg | File:DHL_Logo.svg | DH |
| usps.svg | File:USPS_-_Color_Logo.svg | US |

Source files: `htdocs/profoundui/userdata/ui/wrkordtf/carriers/`. They are not
fetched by the screens: `tools/wrkordtf/stamp-logo.py` inlines them
into `tf-theme.css` as data URIs (classes `.tf-carrier-UP`, `-FX`, `-DH`, `-US`).
Re-run it after replacing a file.
