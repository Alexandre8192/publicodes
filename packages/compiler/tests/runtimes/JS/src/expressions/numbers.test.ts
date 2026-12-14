import { expect, test } from 'bun:test'
import { yaml } from '../compile'

test('notation scientifique et unités explicites', async () => {
	const { grand, petit, unite, masse, taux } = await yaml`
grand: 5e10 > 6
petit: -1.2E-3
unite: 5 e10
masse: 1_000e+2 kg + 123_456 kg
taux: 1e-3 %
`
	expect(grand.evaluate().value).toBe(true)
	expect(petit.evaluate().value).toBe(-0.0012)
	expect(unite.evaluate().value).toBe(5)
	expect(unite.unit).toBe('e10')
	expect(masse.evaluate().value).toBe(223456)
	expect(masse.unit).toBe('kg')
	expect(taux.evaluate().value).toBe(0.001)
	expect(taux.unit).toBe('%')
})

test('zéro exact et plus petit nombre positif représentable', async () => {
	const { zero, minimum } = await yaml`
zero: 0e9999
minimum: 5e-324
`
	expect(zero.evaluate().value).toBe(0)
	expect(minimum.evaluate().value).toBe(Number.MIN_VALUE)
})
