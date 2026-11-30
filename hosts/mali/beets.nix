{ unstable, ... }:
{
  myhm =
    { pkgs, ... }:
    {
      programs.zsh.shellAliases = {
        beet-mine = "beet --config ~/.config/beets/config.mine.yaml";
      };

      home.packages = [ pkgs.qobuz-dl ];

      xdg.configFile."beets/plugins/brainzmashua.py".source = ./beets-brainzmash-ua.py;

      programs.beets = {
        enable = true;

        #package = pkgs.beets-unstable;
        #package = pkgs.beets-unstable.override {
        package = unstable.python3Packages.beets.override {
          pluginOverrides = {
            # Nixpkgs' python314Packages.beets-filetote is marked broken with Beets 2.14+.
            # See https://github.com/gtronset/beets-filetote/issues/402; leave disabled until fixed.
            #dynamicrange = {
            #  enable = true;
            #  propagatedBuildInputs = [ pkgs.beets-dynamicrange ];
            #};
            # hack, remove eventually:
            limit.builtin = true;
            substitute.builtin = true;
            advancedrewrite.builtin = true;
            autobpm.builtin = true;
            # TODO: check back in with https://github.com/9999years/dotfiles/blob/main/config/npingler/pkgs/beets-with-beetcamp.nix
            # to see how they have solved the beetcamp problem
            beetcamp = {
              enable = true;
              propagatedBuildInputs = [ unstable.python3Packages.beetcamp ];
            };
          };
        };
        settings = {
          directory = "/mnt/tank2/media/music/other";
          library = "/mnt/tank2/media/music/other/other2/library.db";
          embedart.auto = true;
          per_disc_numbering = true;
          ui.color = true;
          musicbrainz = {
            host = "api.brainzmash.cc";
            https = true;
            ratelimit = 2;
            ratelimit_interval = 1;
          };
          pluginpath = [ "~/.config/beets/plugins" ];
          plugins = [
            "musicbrainz"
            "badfiles"
            "duplicates"
            "bandcamp"
            "edit"
            "embedart"
            "fetchart"
            "fromfilename"
            "ftintitle"
            "fuzzy"
            #"filetote"
            #"dynamicrange"
            "info"
            "inline"
            "limit"
            #"lyrics"
            "mbsync"
            "missing"
            #"permissions"
            "replaygain"
            "rewrite"
            "scrub"
            "types"
            "brainzmashua"
          ];
          replaygain = {
            backend = "ffmpeg";
            auto = true;
            threads = 4;
            parallel_on_import = true; # don't forget to run `beet write` after import
            peak = "true"; # wtf, why ?
            per_disc = true;
          };
          import = {
            duplicate_action = "ask";
            log = "/mnt/tank2/media/music/other/import.log";
            move = true;
            copy = false;
            #timid = false;
            write = true;
            incremental = false;
            resume = false;
          };
          filetote = {
            extensions = [
              ".cue"
              ".pdf"
            ];
            filenames = "cover.jpg cover.png";
            pairing = {
              enabled = true;
              pairing_only = true;
              extensions = [ ".lrc" ];
            };
          };
          item_fields = {
            multidisc = "1 if disctotal > 1 else 0";
            first_artist = ''
              # import an album to another artists directory, like:
              # Tom Jones │1999│ Burning Down the House [Single, CD, FLAC]
              # to The Cardigans/+singles/Tom Jones & the Cardigans │1999│ Burning Down the House [Single, CD, FLAC]
              # https://github.com/beetbox/beets/discussions/4012#discussioncomment-1021414
              # beet import --set myartist='The Cardigans'
              # we must first check to see if myartist is defined, that is, given on
              # import time, or we raise an NameError exception.
              try:
                myartist
              except NameError:
                import re
                return re.split(',|\\s+(feat(.?|uring)|&|(Vs|Ft).)', albumartist, 1, flags=re.IGNORECASE)[0]
              else:
                return myartist
            '';

            first_artist_singleton = ''
              try:
                myartist
              except NameError:
                import re
                return re.split(',|\\s+(feat(.?|uring)|&|(Vs|Ft).)', artist, 1, flags=re.IGNORECASE)[0]
              else:
                return myartist
            '';
          };
          match = {
            strong_rec_thresh = 0.1;
            max_rec.missing_tracks = "low";
            #required = [ "year" ]; # [ "year" "label" "country"];
            preferred = {
              countries = [
                "XW"
                "US"
              ];
              media = [
                "Digital Media|File"
                "CD"
              ];
              original_year = true;
            };
            ignored = "missing_tracks unmatched_tracks";
            ignored_media = [
              "Data CD"
              "DVD"
              "DVD-Video"
              "Blu-ray"
              "HD-DVD"
              "VCD"
              "SVCD"
              "UMD"
              "VHS"
            ];
          };
          lyrics.auto = false;
          fetchart.auto = true;
          ftintitle.auto = true;
          edit.itemfields = [
            "track"
            "title"
            "artist"
            "album"
            "year"
            "month"
            "day"
          ];
          edit.albumfields = [
            "album"
            "albumartist"
            "albumdisambig"
            "year"
            "month"
            "day"
          ];
          paths = {
            "albumtype:soundtrack" =
              "Soundtracks/%if{$year,$year - }$album%aunique{albumtype albumdisambig year label catalognum releasegroupdisambig} %if{$albumdisambig,($albumdisambig)} - $first_artist [%upper{$format} %if{$bitdepth,\${bitdepth}B-}$samplerate]/%if{$multidisc,$disc-}%if{$track,$track - } $artist - $title";
            default = "$first_artist/%if{$year,$year - }$album%aunique{albumtype albumdisambig year label catalognum releasegroupdisambig} %if{$albumdisambig,($albumdisambig)} [%upper{$format} %if{$bitdepth,\${bitdepth}B-}$samplerate]/%if{$multidisc,$disc-}%if{$track,$track - }$title";
            singleton = "$albumartist/Singles/$title";
            comp = "Various Artists/$album%aunique{}/%if{$track,$track - }$title";
          };
        };
      };
    };
}
