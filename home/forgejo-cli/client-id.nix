# One public PKCE application per device. Forgejo rotates one refresh token
# per (user, application), so sharing an ID invalidates other devices.
# Register with Confidential Client off and http://127.0.0.1:26218/ only.
hostname:
let
  ids = {
    utsuho = "22884595-4a60-4208-bd3f-b7d6480539d0";
    kyuusaku = "a4d4bcfc-fa14-41a2-b5ea-d246fab356eb";
    shiori = "823932cd-3407-49ec-8b73-4f15c765deb9";
    fujiwara = "2b76f540-81dc-4b48-a9d2-45643118701b";
    chiyari = "9f706fce-3b5c-4f98-b904-c0693dc6201a";
    mari = "7d02ec51-4dc6-4dda-b66d-b0df53fab1ea";
  };
in
ids.${hostname} or (throw "Register a dedicated forge.ko.ag fj OAuth application for ${hostname}")
