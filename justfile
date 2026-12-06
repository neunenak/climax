_default:
    @just --list


# Execute the climax-example binary
exec *args:
    lake exec climax-example {{args}}


# Run lake tests
test:
    lake test


# Push to github and personal remote
push-all-remotes:
    jj git push --remote=origin
    jj git push --remote=github
