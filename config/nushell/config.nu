$env.config = {
  show_banner: false
  # SQLite keeps each command's time, folder, duration and exit status;
  # the plain-text format keeps only the command.
  history: {
    file_format: "sqlite"
    # The default (100,000) drops the oldest commands once it is reached.
    max_size: 10_000_000
    sync_on_enter: true
    isolation: false
  }
  table: {
      mode: none
  }
  hooks: {
    pre_prompt: [{
        let direnv = (direnv export json | from json | default {})
        if ($direnv | is-empty) {
          return 
        }
        $direnv
        | items {|key, value|
          {
            key: $key
            value: (if $key in $env.ENV_CONVERSIONS {
              do ($env.ENV_CONVERSIONS | get $key | get from_string) $value
            } else {
              $value
            }) 
            } 
        } | transpose -ird | load-env
    }]
  }
  }

source ~/.cache/starship/init.nu

# >>> p hook >>>
def --env --wrapped p [...args] {
  let f = (mktemp -t p-cd.XXXXXX)
  let ok = try { with-env { PM_CD_FILE: $f } { ^p ...$args }; true } catch { false }
  let dest = (open --raw $f | str trim)
  rm -f $f
  if ($dest | is-not-empty) { cd $dest }
  if not $ok { error make --unspanned { msg: "p failed" } }
}
# <<< p hook <<<
