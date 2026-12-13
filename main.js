import { Elm } from "./src/Main.elm"

const statisticsKey = "statistics-v1"

const statistics = (() => {
  const statistics = window.localStorage?.getItem(statisticsKey)

  if (!statistics) return null

  return JSON.parse(statistics)
})()

const elm = Elm.Main.init({
  node: document.getElementById("elm"),
  flags: {
    statistics: statistics,
  },
})

elm.ports.updateStatistics.subscribe((statistics) => {
  window.localStorage?.setItem(statisticsKey, JSON.stringify(statistics))
})
