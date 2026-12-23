// The tea shop in a real browser
import { serve, run, ask, rpc, chrome, check, same, done, ROOT, freePort } from './lib.mjs';
import path from 'node:path';

const dir = path.join(ROOT, 'examples/site');
const t = await run(['test', dir]);
check(t.code === 0, 'its own tests', t.out);
const s = await serve(dir, await freePort(), { env: { DATABASE: ':memory:' } });
for (const [u, st] of [['/', 200], ['/products', 200], ['/products?sort=price&q=tea', 200], ['/products/mug', 200], ['/about', 200], ['/products/nothing', 404], ['/nowhere', 404]]) same((await ask(s, u, { headers: { Accept: 'text/html' } })).status, st, u);
same((await ask(s, '/products/tea')).headers.location, '/products/green-tea', 'the old address of green tea');
same((await rpc(s, 'Ui.Components.Delivery_quote.quote_delivery', [0])).status, 422, 'no items are refused');
const c = await chrome(await freePort());
if (c) {
  const p = await c.page();
  const click = (text) => p.js(`[...document.querySelectorAll('button,a')].find(b => b.textContent.trim() === ${JSON.stringify(text)}).click()`);
  await p.go(`${s.base}/products/mug`);
  await click('+'); await click('+'); await click('Add to cart');
  await p.until(`document.querySelector('.cart').textContent === 'Cart: 3' && document.querySelector('.in-cart').textContent === '3 in your cart'`, 'the cart counts');
  await click('Dark');
  await click('Products');
  await p.until(`document.querySelector('h1').textContent === 'Products'`, 'a link changes the page');
  same(await p.js(`[document.querySelector('.cart').textContent, document.querySelector('.site').className]`), ['Cart: 3', 'site dark'], 'cart and theme stay');
  for (let i = 0; i < 4; i++) await click('More');
  await click('Ask the shop');
  await p.until(`document.querySelector('.card strong').textContent === 'Free delivery in 2 days'`, 'the shop answers');
  await click('Change');
  await p.until(`document.querySelector('.card').textContent.includes('5 items')`, 'and asks again');
  await click('Home');
  await p.until(`!!document.querySelector('form input')`);
  await p.js(`(() => { const i = document.querySelector('form input'); i.value = 'iron & co'; i.dispatchEvent(new Event('input', { bubbles: true })); i.form.requestSubmit(); })()`);
  await p.until(`location.search === '?q=iron%20%26%20co' && document.querySelector('main').textContent.includes('No products match "iron & co"')`, 'searching');
  same(p.errors, [], 'no errors in the browser');
  await c.close();
}
await s.stop();
done('demo: site');
