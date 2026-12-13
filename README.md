# Elm Blackjack

An implementation of Blackjack in Elm

## Testing

This program uses [elm-program-test](https://github.com/avh4/elm-program-test) to test the application logic in addition to using just regular elm-test for unit tests.

## Development

```sh
npm install
npm run dev      # start the Vite dev server
npm test         # run the Elm tests
npm run review   # run elm-review
npm run build    # build a minified app into dist/
```

## Keeping this repo up to date with the template

This repo was made from [elm-template](https://github.com/Qluxzz/elm-template). The `upstream` remote is already added.

```sh
git fetch upstream
git config rerere.enabled true    # remembers conflict resolutions between merge

# Only the first merge needs --allow-unrelated-histories
git merge upstream/main --allow-unrelated-histories
```

After the first merge, update with `git merge upstream/main`.
