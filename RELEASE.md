# `amazon-mq/rabbitmq-aws` release process

Here are the commands to run when releasing a new version of this project:

```
readonly VER=0.3.1
git checkout -b "rabbitmq-aws-$VER"
sed -i.bak "s/^PROJECT_VERSION =.*/PROJECT_VERSION = $VER/" Makefile
github_changelog_generator --future-release "$VER" --user amazon-mq --project rabbitmq-aws --token "$GITHUB_API_TOKEN"

# Optional - remove last line of CHANGELOG.md

git add CHANGELOG.md Makefile
git commit -a -m "rabbitmq-aws $VER"
git push -u origin "rabbitmq-aws-$VER"
gh pr create --fill
```

- Ensure CI runs successfully for the PR
- Merge PR

```
git checkout main
git pull origin main
git remote prune origin
git branch -d "rabbitmq-aws-$VER"
git tag --annotate --sign --local-user="$GPG_KEY_ID" --message="rabbitmq-aws $VER" "$VER"
git push --tags
```

- Ensure that Erlang/OTP 26.x and Elixir 1.16.x-otp-26 are in your `PATH`

```
git clone --branch v4.2.0 https://github.com/rabbitmq/rabbitmq-server.git rabbitmq-server_4.2.0
cd rabbitmq-server_4.2.0
git clone --branch "$VER" https://github.com/amazon-mq/rabbitmq-aws.git deps/aws
make
make -C deps/aws
make -C deps/aws DIST_AS_EZS=1 dist
cd deps/aws
gh release create "$VER" --verify-tag --title "rabbitmq-aws $VER" --latest --generate-notes "./plugins/aws-$VER.ez"
```

- (Optional) Update generated release on GitHub to add GitHub milestone
