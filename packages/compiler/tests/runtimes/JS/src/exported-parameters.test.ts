import { describe, expect, test } from 'bun:test'
import { compilePublicodesToJS, p } from './compile'

describe('Exported parameters', () => {
	test('reads the input itself even when a reference to it is replaced', async () => {
		const rules = await compilePublicodesToJS(
			`
total:
  public: oui
  valeur: prix + 2
prix:
  par défaut: 5
tarif:
  remplace: prix
  valeur: 12
`,
			{ defaultToPublic: false },
		)

		expect(rules.prix.evaluate().value).toBe(5)
		expect(rules.prix.evaluate({ prix: 0 }).value).toBe(0)
		expect(rules.total.evaluate({ prix: 0 }).value).toBe(14)
	})

	test('tracks a missing input with a qualified name', async () => {
		const rules = await compilePublicodesToJS(
			`
total:
  public: oui
  valeur: offre . coût d'achat + 1
offre:
  avec:
    coût d'achat:
      type: nombre
`,
			{ defaultToPublic: false },
		)
		const key = "offre . coût d'achat"
		const input = rules[key]

		expect(input.evaluate()).toEqual({
			value: p.NotDefined,
			needed: [key],
			missing: [key],
			trace: {},
		})
		expect(input.evaluate({ [key]: 7 }, { cache: true }).value).toBe(7)
	})

	test('reads the supplied inversion target before its formula', async () => {
		const rules = await compilePublicodesToJS(
			`
c:
  public: oui
  inversion numérique:
    avec:
      - a
      - b
    min: 0
    max: 100000
a:
  valeur: c + 10
b: c - 5
`,
			{ defaultToPublic: false },
		)

		const result = rules.a.evaluate({ a: 20, c: 30 })
		expect(result.value).toBe(20)
		expect(result.needed).toEqual(['a'])
		expect(result.missing).toEqual([])
		expect(rules.a.evaluate({ c: 30 }).value).toBe(40)
	})
})
