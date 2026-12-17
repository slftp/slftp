# soulless Ftp

```
                                .
                                ;    .
                               01.   .
                               01;, .:
                               0100 11
                               1010 01
                               0100 01
                             : 1001 00 :
                             :   `0 01 :
       _______     _         :  _____._:___              _
      /      /    / \___     __/          /             / \________
     /  ,___/____/     /     \    _      / \___________/          /
  ___\____      /     /______/    /_____/             /    _     /
 /__     /     /     /      /     ___/ /____      ___/     /    /
   /    /     /     /      /     /2o!  :   /     /  /     _____/
  /     _____/_____       /__   /     .:  /     /  /__   /
 /__   /          /___   /...\_/....:::: /__   /  .   \_/
    \_.001.  1    .100._/            ...    \_/   .
       01    10      10               ::          :
      `10.11 .0  11.01'                `          :
        1000.  .  .000'                 ........  :
        `'`101. .101'`1.......:.........:      :..'
          . `10100'.:         :         :      :
   --->   :.  `10z.`:  <-- ---+- slFtp -+-     :
          1:   .`10f.         :         `......:
          01  .1  `00r.       :.............'
          00  0:  .100'
          01  01.101'
          10  0101' .
          01  01'  .1
          0:  10   00
          :.  1    10
          .   1    0:
              0.    :.
              .     .
```

* open-source
* multithreaded FTP client with native Linux and Windows support
* designed for the "scene"

# Features:
- FTP client, including
    * sitemanager
    * SSL/TLS support
    * SSLFXP (turned on automatically if needed)
    * per site IO/connect timeouts
- Autotrading based on
    * IRC announce
    * dirlisting
- Highly configurable skiplists
- Dynamically rebuild transfer chains based on allowed/complete status of sites
- X-DUPE support
- Condition based rule sets for sites/sections with 50+ conditions, including
    + MP3
        * genre
        * year
        * language
        * number of disks
        * rlsname masks, etc.
    + TV
    + IMDB
    + 0DAY
- Full IRC support 
    * multiple networks
    * multiple chans
    * SSL
    * blowfish (ECB & CBC)
- Highly configurable precatcher
- Genre detection support for MP3
    * IRC and dirlist based
- Genre support for MDVDR/MVID
    * by fetching and parsing nfo file
- Fake checking with many built-in rules
- Affil lists, site infos, racing stats and more
- Text mode user interface
- IRC admin backend
- Multi-SOCKS5 support
    * with anonymous and username/password based authentication
- Ident server support
- And a lot more!

# cbftp / UDP
* The cbftp integration via UDP (race notifications and the `/api/cbftp` proxy) is not supported in this version.
* This version does the FTP/FXP work itself; UDP is a large project of its own.
* If you need it, contact DEADC0DE to get the special version.

# Licence
* You can freely use/mod slFtp, but keep the source open.

# Community
* Join #slftp@LiNKNET

# slftp (c) 2006-2009 believe *** (c) 2009 Soulless Developer Team
