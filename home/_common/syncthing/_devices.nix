{
  definitions = {
    "phinix" = {
      id = "Q7GMTVX-CSOMIDN-YPW3QO7-S2FWTJD-RGHDRNO-6Z7NZBH-WHEQ4KB-RO6OXA3";
    };
    "sol" = {
      id = "IHZMUNS-BBDHWVH-SUC5JHK-ZRLAJZC-IACTHPO-UYCPCOW-GWA3TDM-KRL7LAB";
    };
    "kvasir" = {
      id = "OFUWE6Z-4GYHJI4-75S2BQG-NA65JHK-PGA3P5C-RCZMGIK-MFYNHTW-CJWX6AG";
    };
    "fenrix" = {
      id = "LAX3AZA-OADG4U7-SP3FWXD-YYBIKKS-DHNY3IF-6FIXGYU-VY6W2BI-O773RQD";
    };
    "ygdrasil" = {
      id = "YUOSZO2-HB5ORPT-EH5OUBE-ZZ5EN5Z-EPHI675-4YHOUQH-RFVJUPO-34OXTAR";
    };
    "asahi" = {
      id = "TEK3CC3-2JU5QE2-S55OP5E-PSCFF7K-IMLVPAA-ZBJWE25-4CTNUDB-J7IPIQI";
    };  
  };
  groups = {
    common = [
      "phinix"
      "fenrix"
      "sol"
      "kvasir"
      "ygdrasil"
      "asahi"
    ];
    home = [
      "phinix"
      "sol"
      "ygdrasil"
      "asahi"
    ];
    work = [
      "fenrix"
    ];
  };
}
