# da.gd

### Note

The da.gd upstream has moved to [Codeberg](https://codeberg.org/dagd/dagd). The
GitHub repository remains a read-only mirror as of June, 2026.

### Another note

We love contributions, feature ideas, bug reports. **From thinking, living
organisms.** Clearly-AI-generated patches and issues will be closed with no
action taken on them.

The upstream repository is proudly hosted on [Codeberg](https://codeberg.org)
as mentioned above, and we respect and adhere to the
[spirit of the community](https://blog.codeberg.org/protecting-our-floss-commons-from-llms.html)
there.

## What is da.gd?

da.gd is both a URL shortener and a collection of quick-info tools, written in
PHP and backed by a custom, lightweight framework.

The production site is https://da.gd/ - which primarily brands itself as a URL
shortener. Each URL is checked by multiple safe-browsing lists in an effort to
combat phishing attempts. Additionally, our volunteer abuse-response team is
very active and quick to take down short URLs in the production site which
lead to phishing sites or other malicious content.

As of mid-2026, in the production site (and by default in the repository), new
short URLs are subject to a click-through page for a set time after they are
created. This means a user can see the expanded URL and must click on it
explicitly before they are redirected to it. This is an effort to limit the
utility of da.gd to phishing scammers.

da.gd allows you to use `curl` (or any other http client) to quickly retrieve
various kinds of information such as your IP, useragent, whois for a given
domain or IP, DNS lookups, etc., from an easy-ish-to-remember URL.

Apps are fairly easy to build atop the framework, although the framework is not
currently documented in any meaningful capacity. *I would not suggest using the
framework for real, production sites, there are much better frameworks to use.*
But it's fun to play with and it's been fun to build out.

## What currently works?

`curl da.gd/help` will give you a list of what is currently available on the
production site.

## Getting a dev environment up

There are now docker-compose files in place in the `container` directory to make
the act of getting a development site up easy.

You can get a quick development environment set up by doing this:

* Ensure you have a working `docker-compose` or `podman-compose` setup.
* Clone the dagd repository
* `cd container`
* For docker-compose: `docker-compose up`
* For podman-compose: `podman-compose up`
* Go to <http://localhost:8080/> in your regular browser.

Note that the development environment is entirely ephemeral. Anything stored in
the database will be lost when you `docker-compose down` or
`podman-compose down`.
That is, **the files in `./container/` are not meant for production use**.

## License

ASL 2.0. See `LICENSE` for more details.

## Notes of thank you

We luckily have a good working relationship with several hosts who keep us
online.

- Tornado VPS
- OVH
