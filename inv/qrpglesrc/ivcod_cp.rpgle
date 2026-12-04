**free

//////////////////////////////////////////////////////////////////////////
// IVCOD_CP - the inventory application's fixed code lists
//
// The one place that lists every fixed code a screen can prompt with F4,
// with its description, in display order.  IVPCODR (the shared code-list
// prompt window) shows them, and IVLOCS validates zone and location types
// against them.  Each list matches the CHECK constraint of the column it
// fills exactly:
//
//   List       Codes                        Column(s) and constraint
//   ---------  ---------------------------  ---------------------------------
//   ITEMSTAT   A I O                        item_master.status
//                                           (iv_item_status_ck)
//   YESNO      Y N                          every Y/N flag: lot_controlled,
//                                           active, allow_negative, the
//                                           reason flags, requires_approval,
//                                           required, locked
//   MULTIVAL   N Y                          attribute_def.multi_value
//                                           (iv_atrdef_multi_ck: Y only
//                                           for data type LIST; the tag
//                                           column says which types take
//                                           each code, as for SRCHOP)
//   MISSFLT    Y                            item list "missing required only"
//                                           filter (Y or blank; no column)
//   UOMTYPE    COUNT WEIGHT VOLUME          unit_of_measure.uom_type
//                                           (iv_uom_type_ck)
//   ZONETYPE   DRY COOLER FREEZER DOCK QUAR warehouse_zone.zone_type
//                                           (iv_zone_type_ck)
//   LOCTYPE    PICK BULK STAGE DOCK QUAR    bin_location.location_type
//                                           (iv_loc_type_ck)
//   RSNDIR     + - B                        reason_code.direction
//                                           (iv_reason_dir_ck)
//   ATRTYPE    CHAR NUM DATE BOOL LIST      attribute_def.data_type
//                                           (iv_atrdef_type_ck)
//   ATRTARGET  ITEM LOT                     attribute_def.target and
//                                           attribute_binding.target
//                                           (iv_atrdef_target_ck,
//                                           iv_atrbnd_target_ck)
//   BNDSCOPE   MAJOR MINOR ITEM             attribute_binding.scope
//                                           (iv_atrbnd_scope_ck)
//   SRCHOP     = <> < <= > >= CT ANY        attribute search operators (not
//                                           stored); the tag column says
//                                           which data types take each one (* = all)
//   RACKLVL    A to Z                       rack level letter of a bin code
//                                           (no column: IVLOCS LEVELS, the
//                                           bin range window's levels)
//   COUNTRY    ISO 3166-1 alpha-2 (249)     warehouse_master.country (no
//                                           constraint; IVWHSR checks two
//                                           letters, so a code missing
//                                           here can still be typed)
//   USSTATE    50 states, DC, AS GU MP PR   warehouse_master.state when the
//              UM VI (USPS codes)           country is US (no constraint;
//                                           IVWHSR checks two letters)
//
// A blank code that a column also allows (attribute_binding.
// override_required ' ', the list screens' "blank = all" filters) is not
// in a list: the caller passes IVPCODR a text for a blank entry instead.
//
// Each entry: list id (10), code (10), tags (10), description (40).  To
// add a code, add its entry next to the others of its list and raise
// IVCOD_ENTRIES.  Never add a code here that the table does not allow.
//////////////////////////////////////////////////////////////////////////

dcl-c IVCOD_ENTRIES 374;

dcl-ds ivcodList qualified;
  // Item status
  *n char(70) inz('ITEMSTAT  A                   Active');
  *n char(70) inz('ITEMSTAT  I                   Inactive');
  *n char(70) inz('ITEMSTAT  O                   Obsolete');
  // Every Y/N flag
  *n char(70) inz('YESNO     Y                   Yes');
  *n char(70) inz('YESNO     N                   No');
  // Multi-value flag: the tag is the data type that allows the code
  *n char(70) inz('MULTIVAL  N         *         No: one value');
  *n char(70) inz('MULTIVAL  Y         LIST      Yes: several values (LIST only)');
  // Item list filter: missing required only
  *n char(70) inz('MISSFLT   Y                   Only items missing a required value');
  // Unit of measure type
  *n char(70) inz('UOMTYPE   COUNT               Counted in units');
  *n char(70) inz('UOMTYPE   WEIGHT              Weight');
  *n char(70) inz('UOMTYPE   VOLUME              Volume');
  // Zone type
  *n char(70) inz('ZONETYPE  DRY                 Ambient dry storage');
  *n char(70) inz('ZONETYPE  COOLER              Refrigerated');
  *n char(70) inz('ZONETYPE  FREEZER             Frozen');
  *n char(70) inz('ZONETYPE  DOCK                Receiving and shipping dock');
  *n char(70) inz('ZONETYPE  QUAR                Quarantine and QC hold');
  // Bin location type
  *n char(70) inz('LOCTYPE   PICK                Pick face');
  *n char(70) inz('LOCTYPE   BULK                Bulk reserve storage');
  *n char(70) inz('LOCTYPE   STAGE               Staging lane');
  *n char(70) inz('LOCTYPE   DOCK                Dock door');
  *n char(70) inz('LOCTYPE   QUAR                Quarantine bay');
  // Reason code direction
  *n char(70) inz('RSNDIR    +                   Increases stock');
  *n char(70) inz('RSNDIR    -                   Decreases stock');
  *n char(70) inz('RSNDIR    B                   Either direction');
  // Attribute data type
  *n char(70) inz('ATRTYPE   CHAR                Text');
  *n char(70) inz('ATRTYPE   NUM                 Number');
  *n char(70) inz('ATRTYPE   DATE                Date');
  *n char(70) inz('ATRTYPE   BOOL                Yes/no (Y or N)');
  *n char(70) inz('ATRTYPE   LIST                Value from a list');
  // Attribute target
  *n char(70) inz('ATRTARGET ITEM                Describes the item');
  *n char(70) inz('ATRTARGET LOT                 Describes a lot of the item');
  // Binding scope
  *n char(70) inz('BNDSCOPE  MAJOR               Every item in a major class');
  *n char(70) inz('BNDSCOPE  MINOR               Every item in a minor class');
  *n char(70) inz('BNDSCOPE  ITEM                One item');
  // Attribute search operators; tags = the data types that take them
  *n char(70) inz('SRCHOP    =         *         Equal to');
  *n char(70) inz('SRCHOP    <>        NUM DATE  Not equal to');
  *n char(70) inz('SRCHOP    <         NUM DATE  Less than');
  *n char(70) inz('SRCHOP    <=        NUM DATE  Less than or equal to');
  *n char(70) inz('SRCHOP    >         NUM DATE  Greater than');
  *n char(70) inz('SRCHOP    >=        NUM DATE  Greater than or equal to');
  *n char(70) inz('SRCHOP    CT        CHAR      Contains (text)');
  *n char(70) inz('SRCHOP    ANY       LIST      Has any of (comma-separated)');
  // Rack level letters (bin codes PREFIX+AA-BB-L)
  *n char(70) inz('RACKLVL   A                   Level A');
  *n char(70) inz('RACKLVL   B                   Level B');
  *n char(70) inz('RACKLVL   C                   Level C');
  *n char(70) inz('RACKLVL   D                   Level D');
  *n char(70) inz('RACKLVL   E                   Level E');
  *n char(70) inz('RACKLVL   F                   Level F');
  *n char(70) inz('RACKLVL   G                   Level G');
  *n char(70) inz('RACKLVL   H                   Level H');
  *n char(70) inz('RACKLVL   I                   Level I');
  *n char(70) inz('RACKLVL   J                   Level J');
  *n char(70) inz('RACKLVL   K                   Level K');
  *n char(70) inz('RACKLVL   L                   Level L');
  *n char(70) inz('RACKLVL   M                   Level M');
  *n char(70) inz('RACKLVL   N                   Level N');
  *n char(70) inz('RACKLVL   O                   Level O');
  *n char(70) inz('RACKLVL   P                   Level P');
  *n char(70) inz('RACKLVL   Q                   Level Q');
  *n char(70) inz('RACKLVL   R                   Level R');
  *n char(70) inz('RACKLVL   S                   Level S');
  *n char(70) inz('RACKLVL   T                   Level T');
  *n char(70) inz('RACKLVL   U                   Level U');
  *n char(70) inz('RACKLVL   V                   Level V');
  *n char(70) inz('RACKLVL   W                   Level W');
  *n char(70) inz('RACKLVL   X                   Level X');
  *n char(70) inz('RACKLVL   Y                   Level Y');
  *n char(70) inz('RACKLVL   Z                   Level Z');
  // Country (ISO 3166-1 alpha-2), in code order
  *n char(70) inz('COUNTRY   AD                  Andorra');
  *n char(70) inz('COUNTRY   AE                  United Arab Emirates');
  *n char(70) inz('COUNTRY   AF                  Afghanistan');
  *n char(70) inz('COUNTRY   AG                  Antigua and Barbuda');
  *n char(70) inz('COUNTRY   AI                  Anguilla');
  *n char(70) inz('COUNTRY   AL                  Albania');
  *n char(70) inz('COUNTRY   AM                  Armenia');
  *n char(70) inz('COUNTRY   AO                  Angola');
  *n char(70) inz('COUNTRY   AQ                  Antarctica');
  *n char(70) inz('COUNTRY   AR                  Argentina');
  *n char(70) inz('COUNTRY   AS                  American Samoa');
  *n char(70) inz('COUNTRY   AT                  Austria');
  *n char(70) inz('COUNTRY   AU                  Australia');
  *n char(70) inz('COUNTRY   AW                  Aruba');
  *n char(70) inz('COUNTRY   AX                  Aland Islands');
  *n char(70) inz('COUNTRY   AZ                  Azerbaijan');
  *n char(70) inz('COUNTRY   BA                  Bosnia and Herzegovina');
  *n char(70) inz('COUNTRY   BB                  Barbados');
  *n char(70) inz('COUNTRY   BD                  Bangladesh');
  *n char(70) inz('COUNTRY   BE                  Belgium');
  *n char(70) inz('COUNTRY   BF                  Burkina Faso');
  *n char(70) inz('COUNTRY   BG                  Bulgaria');
  *n char(70) inz('COUNTRY   BH                  Bahrain');
  *n char(70) inz('COUNTRY   BI                  Burundi');
  *n char(70) inz('COUNTRY   BJ                  Benin');
  *n char(70) inz('COUNTRY   BL                  Saint Barthelemy');
  *n char(70) inz('COUNTRY   BM                  Bermuda');
  *n char(70) inz('COUNTRY   BN                  Brunei Darussalam');
  *n char(70) inz('COUNTRY   BO                  Bolivia');
  *n char(70) inz('COUNTRY   BQ                  Bonaire, Sint Eustatius and Saba');
  *n char(70) inz('COUNTRY   BR                  Brazil');
  *n char(70) inz('COUNTRY   BS                  Bahamas');
  *n char(70) inz('COUNTRY   BT                  Bhutan');
  *n char(70) inz('COUNTRY   BV                  Bouvet Island');
  *n char(70) inz('COUNTRY   BW                  Botswana');
  *n char(70) inz('COUNTRY   BY                  Belarus');
  *n char(70) inz('COUNTRY   BZ                  Belize');
  *n char(70) inz('COUNTRY   CA                  Canada');
  *n char(70) inz('COUNTRY   CC                  Cocos (Keeling) Islands');
  *n char(70) inz('COUNTRY   CD                  Congo (Democratic Republic)');
  *n char(70) inz('COUNTRY   CF                  Central African Republic');
  *n char(70) inz('COUNTRY   CG                  Congo');
  *n char(70) inz('COUNTRY   CH                  Switzerland');
  *n char(70) inz('COUNTRY   CI                  Cote d''Ivoire');
  *n char(70) inz('COUNTRY   CK                  Cook Islands');
  *n char(70) inz('COUNTRY   CL                  Chile');
  *n char(70) inz('COUNTRY   CM                  Cameroon');
  *n char(70) inz('COUNTRY   CN                  China');
  *n char(70) inz('COUNTRY   CO                  Colombia');
  *n char(70) inz('COUNTRY   CR                  Costa Rica');
  *n char(70) inz('COUNTRY   CU                  Cuba');
  *n char(70) inz('COUNTRY   CV                  Cabo Verde');
  *n char(70) inz('COUNTRY   CW                  Curacao');
  *n char(70) inz('COUNTRY   CX                  Christmas Island');
  *n char(70) inz('COUNTRY   CY                  Cyprus');
  *n char(70) inz('COUNTRY   CZ                  Czechia');
  *n char(70) inz('COUNTRY   DE                  Germany');
  *n char(70) inz('COUNTRY   DJ                  Djibouti');
  *n char(70) inz('COUNTRY   DK                  Denmark');
  *n char(70) inz('COUNTRY   DM                  Dominica');
  *n char(70) inz('COUNTRY   DO                  Dominican Republic');
  *n char(70) inz('COUNTRY   DZ                  Algeria');
  *n char(70) inz('COUNTRY   EC                  Ecuador');
  *n char(70) inz('COUNTRY   EE                  Estonia');
  *n char(70) inz('COUNTRY   EG                  Egypt');
  *n char(70) inz('COUNTRY   EH                  Western Sahara');
  *n char(70) inz('COUNTRY   ER                  Eritrea');
  *n char(70) inz('COUNTRY   ES                  Spain');
  *n char(70) inz('COUNTRY   ET                  Ethiopia');
  *n char(70) inz('COUNTRY   FI                  Finland');
  *n char(70) inz('COUNTRY   FJ                  Fiji');
  *n char(70) inz('COUNTRY   FK                  Falkland Islands (Malvinas)');
  *n char(70) inz('COUNTRY   FM                  Micronesia');
  *n char(70) inz('COUNTRY   FO                  Faroe Islands');
  *n char(70) inz('COUNTRY   FR                  France');
  *n char(70) inz('COUNTRY   GA                  Gabon');
  *n char(70) inz('COUNTRY   GB                  United Kingdom');
  *n char(70) inz('COUNTRY   GD                  Grenada');
  *n char(70) inz('COUNTRY   GE                  Georgia');
  *n char(70) inz('COUNTRY   GF                  French Guiana');
  *n char(70) inz('COUNTRY   GG                  Guernsey');
  *n char(70) inz('COUNTRY   GH                  Ghana');
  *n char(70) inz('COUNTRY   GI                  Gibraltar');
  *n char(70) inz('COUNTRY   GL                  Greenland');
  *n char(70) inz('COUNTRY   GM                  Gambia');
  *n char(70) inz('COUNTRY   GN                  Guinea');
  *n char(70) inz('COUNTRY   GP                  Guadeloupe');
  *n char(70) inz('COUNTRY   GQ                  Equatorial Guinea');
  *n char(70) inz('COUNTRY   GR                  Greece');
  *n char(70) inz('COUNTRY   GS                  South Georgia and S. Sandwich Is.');
  *n char(70) inz('COUNTRY   GT                  Guatemala');
  *n char(70) inz('COUNTRY   GU                  Guam');
  *n char(70) inz('COUNTRY   GW                  Guinea-Bissau');
  *n char(70) inz('COUNTRY   GY                  Guyana');
  *n char(70) inz('COUNTRY   HK                  Hong Kong');
  *n char(70) inz('COUNTRY   HM                  Heard and McDonald Islands');
  *n char(70) inz('COUNTRY   HN                  Honduras');
  *n char(70) inz('COUNTRY   HR                  Croatia');
  *n char(70) inz('COUNTRY   HT                  Haiti');
  *n char(70) inz('COUNTRY   HU                  Hungary');
  *n char(70) inz('COUNTRY   ID                  Indonesia');
  *n char(70) inz('COUNTRY   IE                  Ireland');
  *n char(70) inz('COUNTRY   IL                  Israel');
  *n char(70) inz('COUNTRY   IM                  Isle of Man');
  *n char(70) inz('COUNTRY   IN                  India');
  *n char(70) inz('COUNTRY   IO                  British Indian Ocean Territory');
  *n char(70) inz('COUNTRY   IQ                  Iraq');
  *n char(70) inz('COUNTRY   IR                  Iran');
  *n char(70) inz('COUNTRY   IS                  Iceland');
  *n char(70) inz('COUNTRY   IT                  Italy');
  *n char(70) inz('COUNTRY   JE                  Jersey');
  *n char(70) inz('COUNTRY   JM                  Jamaica');
  *n char(70) inz('COUNTRY   JO                  Jordan');
  *n char(70) inz('COUNTRY   JP                  Japan');
  *n char(70) inz('COUNTRY   KE                  Kenya');
  *n char(70) inz('COUNTRY   KG                  Kyrgyzstan');
  *n char(70) inz('COUNTRY   KH                  Cambodia');
  *n char(70) inz('COUNTRY   KI                  Kiribati');
  *n char(70) inz('COUNTRY   KM                  Comoros');
  *n char(70) inz('COUNTRY   KN                  Saint Kitts and Nevis');
  *n char(70) inz('COUNTRY   KP                  Korea (Democratic People''s Rep.)');
  *n char(70) inz('COUNTRY   KR                  Korea (Republic of)');
  *n char(70) inz('COUNTRY   KW                  Kuwait');
  *n char(70) inz('COUNTRY   KY                  Cayman Islands');
  *n char(70) inz('COUNTRY   KZ                  Kazakhstan');
  *n char(70) inz('COUNTRY   LA                  Lao People''s Democratic Republic');
  *n char(70) inz('COUNTRY   LB                  Lebanon');
  *n char(70) inz('COUNTRY   LC                  Saint Lucia');
  *n char(70) inz('COUNTRY   LI                  Liechtenstein');
  *n char(70) inz('COUNTRY   LK                  Sri Lanka');
  *n char(70) inz('COUNTRY   LR                  Liberia');
  *n char(70) inz('COUNTRY   LS                  Lesotho');
  *n char(70) inz('COUNTRY   LT                  Lithuania');
  *n char(70) inz('COUNTRY   LU                  Luxembourg');
  *n char(70) inz('COUNTRY   LV                  Latvia');
  *n char(70) inz('COUNTRY   LY                  Libya');
  *n char(70) inz('COUNTRY   MA                  Morocco');
  *n char(70) inz('COUNTRY   MC                  Monaco');
  *n char(70) inz('COUNTRY   MD                  Moldova');
  *n char(70) inz('COUNTRY   ME                  Montenegro');
  *n char(70) inz('COUNTRY   MF                  Saint Martin (French part)');
  *n char(70) inz('COUNTRY   MG                  Madagascar');
  *n char(70) inz('COUNTRY   MH                  Marshall Islands');
  *n char(70) inz('COUNTRY   MK                  North Macedonia');
  *n char(70) inz('COUNTRY   ML                  Mali');
  *n char(70) inz('COUNTRY   MM                  Myanmar');
  *n char(70) inz('COUNTRY   MN                  Mongolia');
  *n char(70) inz('COUNTRY   MO                  Macao');
  *n char(70) inz('COUNTRY   MP                  Northern Mariana Islands');
  *n char(70) inz('COUNTRY   MQ                  Martinique');
  *n char(70) inz('COUNTRY   MR                  Mauritania');
  *n char(70) inz('COUNTRY   MS                  Montserrat');
  *n char(70) inz('COUNTRY   MT                  Malta');
  *n char(70) inz('COUNTRY   MU                  Mauritius');
  *n char(70) inz('COUNTRY   MV                  Maldives');
  *n char(70) inz('COUNTRY   MW                  Malawi');
  *n char(70) inz('COUNTRY   MX                  Mexico');
  *n char(70) inz('COUNTRY   MY                  Malaysia');
  *n char(70) inz('COUNTRY   MZ                  Mozambique');
  *n char(70) inz('COUNTRY   NA                  Namibia');
  *n char(70) inz('COUNTRY   NC                  New Caledonia');
  *n char(70) inz('COUNTRY   NE                  Niger');
  *n char(70) inz('COUNTRY   NF                  Norfolk Island');
  *n char(70) inz('COUNTRY   NG                  Nigeria');
  *n char(70) inz('COUNTRY   NI                  Nicaragua');
  *n char(70) inz('COUNTRY   NL                  Netherlands');
  *n char(70) inz('COUNTRY   NO                  Norway');
  *n char(70) inz('COUNTRY   NP                  Nepal');
  *n char(70) inz('COUNTRY   NR                  Nauru');
  *n char(70) inz('COUNTRY   NU                  Niue');
  *n char(70) inz('COUNTRY   NZ                  New Zealand');
  *n char(70) inz('COUNTRY   OM                  Oman');
  *n char(70) inz('COUNTRY   PA                  Panama');
  *n char(70) inz('COUNTRY   PE                  Peru');
  *n char(70) inz('COUNTRY   PF                  French Polynesia');
  *n char(70) inz('COUNTRY   PG                  Papua New Guinea');
  *n char(70) inz('COUNTRY   PH                  Philippines');
  *n char(70) inz('COUNTRY   PK                  Pakistan');
  *n char(70) inz('COUNTRY   PL                  Poland');
  *n char(70) inz('COUNTRY   PM                  Saint Pierre and Miquelon');
  *n char(70) inz('COUNTRY   PN                  Pitcairn');
  *n char(70) inz('COUNTRY   PR                  Puerto Rico');
  *n char(70) inz('COUNTRY   PS                  Palestine, State of');
  *n char(70) inz('COUNTRY   PT                  Portugal');
  *n char(70) inz('COUNTRY   PW                  Palau');
  *n char(70) inz('COUNTRY   PY                  Paraguay');
  *n char(70) inz('COUNTRY   QA                  Qatar');
  *n char(70) inz('COUNTRY   RE                  Reunion');
  *n char(70) inz('COUNTRY   RO                  Romania');
  *n char(70) inz('COUNTRY   RS                  Serbia');
  *n char(70) inz('COUNTRY   RU                  Russian Federation');
  *n char(70) inz('COUNTRY   RW                  Rwanda');
  *n char(70) inz('COUNTRY   SA                  Saudi Arabia');
  *n char(70) inz('COUNTRY   SB                  Solomon Islands');
  *n char(70) inz('COUNTRY   SC                  Seychelles');
  *n char(70) inz('COUNTRY   SD                  Sudan');
  *n char(70) inz('COUNTRY   SE                  Sweden');
  *n char(70) inz('COUNTRY   SG                  Singapore');
  *n char(70) inz('COUNTRY   SH                  Saint Helena, Ascension, Tristan');
  *n char(70) inz('COUNTRY   SI                  Slovenia');
  *n char(70) inz('COUNTRY   SJ                  Svalbard and Jan Mayen');
  *n char(70) inz('COUNTRY   SK                  Slovakia');
  *n char(70) inz('COUNTRY   SL                  Sierra Leone');
  *n char(70) inz('COUNTRY   SM                  San Marino');
  *n char(70) inz('COUNTRY   SN                  Senegal');
  *n char(70) inz('COUNTRY   SO                  Somalia');
  *n char(70) inz('COUNTRY   SR                  Suriname');
  *n char(70) inz('COUNTRY   SS                  South Sudan');
  *n char(70) inz('COUNTRY   ST                  Sao Tome and Principe');
  *n char(70) inz('COUNTRY   SV                  El Salvador');
  *n char(70) inz('COUNTRY   SX                  Sint Maarten (Dutch part)');
  *n char(70) inz('COUNTRY   SY                  Syrian Arab Republic');
  *n char(70) inz('COUNTRY   SZ                  Eswatini');
  *n char(70) inz('COUNTRY   TC                  Turks and Caicos Islands');
  *n char(70) inz('COUNTRY   TD                  Chad');
  *n char(70) inz('COUNTRY   TF                  French Southern Territories');
  *n char(70) inz('COUNTRY   TG                  Togo');
  *n char(70) inz('COUNTRY   TH                  Thailand');
  *n char(70) inz('COUNTRY   TJ                  Tajikistan');
  *n char(70) inz('COUNTRY   TK                  Tokelau');
  *n char(70) inz('COUNTRY   TL                  Timor-Leste');
  *n char(70) inz('COUNTRY   TM                  Turkmenistan');
  *n char(70) inz('COUNTRY   TN                  Tunisia');
  *n char(70) inz('COUNTRY   TO                  Tonga');
  *n char(70) inz('COUNTRY   TR                  Turkiye');
  *n char(70) inz('COUNTRY   TT                  Trinidad and Tobago');
  *n char(70) inz('COUNTRY   TV                  Tuvalu');
  *n char(70) inz('COUNTRY   TW                  Taiwan');
  *n char(70) inz('COUNTRY   TZ                  Tanzania');
  *n char(70) inz('COUNTRY   UA                  Ukraine');
  *n char(70) inz('COUNTRY   UG                  Uganda');
  *n char(70) inz('COUNTRY   UM                  U.S. Minor Outlying Islands');
  *n char(70) inz('COUNTRY   US                  United States of America');
  *n char(70) inz('COUNTRY   UY                  Uruguay');
  *n char(70) inz('COUNTRY   UZ                  Uzbekistan');
  *n char(70) inz('COUNTRY   VA                  Holy See');
  *n char(70) inz('COUNTRY   VC                  Saint Vincent and the Grenadines');
  *n char(70) inz('COUNTRY   VE                  Venezuela');
  *n char(70) inz('COUNTRY   VG                  Virgin Islands (British)');
  *n char(70) inz('COUNTRY   VI                  Virgin Islands (U.S.)');
  *n char(70) inz('COUNTRY   VN                  Viet Nam');
  *n char(70) inz('COUNTRY   VU                  Vanuatu');
  *n char(70) inz('COUNTRY   WF                  Wallis and Futuna');
  *n char(70) inz('COUNTRY   WS                  Samoa');
  *n char(70) inz('COUNTRY   YE                  Yemen');
  *n char(70) inz('COUNTRY   YT                  Mayotte');
  *n char(70) inz('COUNTRY   ZA                  South Africa');
  *n char(70) inz('COUNTRY   ZM                  Zambia');
  *n char(70) inz('COUNTRY   ZW                  Zimbabwe');
  // US state, DC and territory (USPS codes)
  *n char(70) inz('USSTATE   AL                  Alabama');
  *n char(70) inz('USSTATE   AK                  Alaska');
  *n char(70) inz('USSTATE   AZ                  Arizona');
  *n char(70) inz('USSTATE   AR                  Arkansas');
  *n char(70) inz('USSTATE   CA                  California');
  *n char(70) inz('USSTATE   CO                  Colorado');
  *n char(70) inz('USSTATE   CT                  Connecticut');
  *n char(70) inz('USSTATE   DE                  Delaware');
  *n char(70) inz('USSTATE   DC                  District of Columbia');
  *n char(70) inz('USSTATE   FL                  Florida');
  *n char(70) inz('USSTATE   GA                  Georgia');
  *n char(70) inz('USSTATE   HI                  Hawaii');
  *n char(70) inz('USSTATE   ID                  Idaho');
  *n char(70) inz('USSTATE   IL                  Illinois');
  *n char(70) inz('USSTATE   IN                  Indiana');
  *n char(70) inz('USSTATE   IA                  Iowa');
  *n char(70) inz('USSTATE   KS                  Kansas');
  *n char(70) inz('USSTATE   KY                  Kentucky');
  *n char(70) inz('USSTATE   LA                  Louisiana');
  *n char(70) inz('USSTATE   ME                  Maine');
  *n char(70) inz('USSTATE   MD                  Maryland');
  *n char(70) inz('USSTATE   MA                  Massachusetts');
  *n char(70) inz('USSTATE   MI                  Michigan');
  *n char(70) inz('USSTATE   MN                  Minnesota');
  *n char(70) inz('USSTATE   MS                  Mississippi');
  *n char(70) inz('USSTATE   MO                  Missouri');
  *n char(70) inz('USSTATE   MT                  Montana');
  *n char(70) inz('USSTATE   NE                  Nebraska');
  *n char(70) inz('USSTATE   NV                  Nevada');
  *n char(70) inz('USSTATE   NH                  New Hampshire');
  *n char(70) inz('USSTATE   NJ                  New Jersey');
  *n char(70) inz('USSTATE   NM                  New Mexico');
  *n char(70) inz('USSTATE   NY                  New York');
  *n char(70) inz('USSTATE   NC                  North Carolina');
  *n char(70) inz('USSTATE   ND                  North Dakota');
  *n char(70) inz('USSTATE   OH                  Ohio');
  *n char(70) inz('USSTATE   OK                  Oklahoma');
  *n char(70) inz('USSTATE   OR                  Oregon');
  *n char(70) inz('USSTATE   PA                  Pennsylvania');
  *n char(70) inz('USSTATE   RI                  Rhode Island');
  *n char(70) inz('USSTATE   SC                  South Carolina');
  *n char(70) inz('USSTATE   SD                  South Dakota');
  *n char(70) inz('USSTATE   TN                  Tennessee');
  *n char(70) inz('USSTATE   TX                  Texas');
  *n char(70) inz('USSTATE   UT                  Utah');
  *n char(70) inz('USSTATE   VT                  Vermont');
  *n char(70) inz('USSTATE   VA                  Virginia');
  *n char(70) inz('USSTATE   WA                  Washington');
  *n char(70) inz('USSTATE   WV                  West Virginia');
  *n char(70) inz('USSTATE   WI                  Wisconsin');
  *n char(70) inz('USSTATE   WY                  Wyoming');
  *n char(70) inz('USSTATE   AS                  American Samoa (territory)');
  *n char(70) inz('USSTATE   GU                  Guam (territory)');
  *n char(70) inz('USSTATE   MP                  Northern Mariana Is. (territory)');
  *n char(70) inz('USSTATE   PR                  Puerto Rico (territory)');
  *n char(70) inz('USSTATE   UM                  U.S. Minor Outlying Is. (territory)');
  *n char(70) inz('USSTATE   VI                  U.S. Virgin Islands (territory)');
  entry char(70) dim(IVCOD_ENTRIES) pos(1);
end-ds;
