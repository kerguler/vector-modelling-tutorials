import os
from dotenv import load_dotenv
load_dotenv(dotenv_path="/run/secrets/hub_env")  # mount .env into Hub container

from oauthenticator.google import GoogleOAuthenticator

HUB_CONNECT_URL = os.getenv("HUB_CONNECT_URL", "http://tutorials-jupyterhub:8000")
compose_name = os.getenv("COMPOSE_PROJECT_NAME", "")
shared_data_folder = os.getenv("SHARED_DATA_FOLDER", "")
shared_tutorials_folder = os.getenv("SHARED_TUTORIALS_FOLDER", "")
idle_token = os.getenv("IDLE_CULLER_TOKEN")
provider = os.getenv("OAUTH_PROVIDER", "google").strip().lower()

# --- Core Hub ---
c.JupyterHub.base_url = "/tutorials"
c.JupyterHub.bind_url = "http://:8000/tutorials"
c.JupyterHub.cookie_secret_file = "/srv/jupyterhub/jupyterhub_cookie_secret"
c.JupyterHub.db_url = "sqlite:////srv/jupyterhub/jupyterhub.sqlite"
c.JupyterHub.log_level = "INFO"
c.JupyterHub.cleanup_servers = True
c.JupyterHub.logo_file = "/usr/local/share/jupyterhub/static/images/veclim_logo.svg"

# Auth: OAuthenticator
c.JupyterHub.authenticator_class = GoogleOAuthenticator
c.GoogleOAuthenticator.client_id = os.getenv("GOOGLE_CLIENT_ID")
c.GoogleOAuthenticator.client_secret = os.getenv("GOOGLE_CLIENT_SECRET")
c.GoogleOAuthenticator.oauth_callback_url = os.getenv("OAUTH_CALLBACK_URL")
# Admin users (these must also exist in the host system)
c.Authenticator.admin_users = {"kerguler@gmail.com"}

APPROVED_GROUP = "approved"
c.Authenticator.allow_all = True

#c.JupyterHub.load_groups = {
#    APPROVED_GROUP: {
#        "users": [
#            "kerguler@gmail.com",
#            "veclim.cyi@gmail.com",
#            "daniele.dare@fmach.it",
#            "proestosy@gmail.com",
#            "pantelisgeor@gmail.com",
#            "mariehermy87@gmail.com",
#            "jaydmarks227@gmail.com",
#            "pharamakas.a@gmail.com",
#            "pharmakas007@gmail.com",
#            "ahmet.arca82@gmail.com",
#            "pachrysanthi@gmail.com",
#        ]
#    }
#}


def is_approved(user):
    return user.admin or any(g.name == APPROVED_GROUP for g in user.groups)


def landing_page(handler):
    user = handler.current_user
    if user is not None and not is_approved(user):
        return handler.hub.base_url + "home"
    return handler.hub.base_url + "spawn"


c.JupyterHub.default_url = landing_page


def require_approval(spawner):
    user = spawner.user
    if is_approved(user):
        return
    from tornado import web
    msg = ("Your account (%s) is waiting for approval by an administrator. "
           "You will be able to start your server once it has been approved." % user.name)
    err = web.HTTPError(403, msg)
    err.jupyterhub_message = msg
    raise err


c.Spawner.pre_spawn_hook = require_approval


c.JupyterHub.redirect_to_server = False


NOTIFY_EMAIL_TO = [
    address.strip()
    for address in os.getenv(
        "NOTIFY_EMAIL_TO", "veclim.cyi@gmail.com"
    ).split(",")
    if address.strip()
]


def _send_mail(subject, body):
    import smtplib
    import ssl
    from email.message import EmailMessage

    host = os.getenv("SMTP_HOST", "").strip()
    port = int(os.getenv("SMTP_PORT", "587"))
    username = os.getenv("SMTP_USER", "").strip()
    password = os.getenv("SMTP_PASSWORD", "")
    sender = (
        os.getenv("SMTP_FROM", "").strip()
        or username
    )

    if not host:
        raise RuntimeError("SMTP_HOST is not configured")

    if not NOTIFY_EMAIL_TO:
        raise RuntimeError("NOTIFY_EMAIL_TO is empty")

    if not sender:
        raise RuntimeError("SMTP_FROM or SMTP_USER is required")

    msg = EmailMessage()
    msg["Subject"] = subject
    msg["From"] = sender
    msg["To"] = ", ".join(NOTIFY_EMAIL_TO)
    msg.set_content(body)

    context = ssl.create_default_context()

    if port == 465:
        with smtplib.SMTP_SSL(
            host, port, timeout=20, context=context
        ) as server:
            if username:
                server.login(username, password)
            server.send_message(msg)
    else:
        with smtplib.SMTP(
            host, port, timeout=20
        ) as server:
            server.ehlo()

            if os.getenv("SMTP_STARTTLS", "1") == "1":
                server.starttls(context=context)
                server.ehlo()

            if username:
                server.login(username, password)

            server.send_message(msg)


async def notify_new_user(
    authenticator, handler, authentication
):
    import asyncio
    from datetime import datetime, timezone

    name = authentication["name"]

    # Notify only for first-time registrations.
    if handler.find_user(name) is not None:
        return authentication

    public_url = os.getenv(
        "HUB_PUBLIC_URL", ""
    ).strip().rstrip("/")

    # HUB_PUBLIC_URL should be the site origin,
    # for example https://veclim.com
    if public_url:
        admin_url = (
            public_url
            + handler.hub.base_url
            + "admin"
        )
    else:
        request = handler.request
        admin_url = (
            f"{request.protocol}://{request.host}"
            + handler.hub.base_url
            + "admin"
        )

    timestamp = datetime.now(timezone.utc).strftime(
        "%Y-%m-%d %H:%M UTC"
    )

    subject = (
        f"VEClim JupyterHub: access request from {name}"
    )

    body = (
        "A new user has signed in to the "
        "VEClim Tutorials JupyterHub.\n\n"
        f"User: {name}\n"
        f"Time: {timestamp}\n\n"
        "The user is waiting for approval.\n\n"
        "Admin page:\n"
        f"{admin_url}\n\n"
        "Grant access by adding the user "
        "to the 'approved' group."
    )

    try:
        loop = asyncio.get_running_loop()
        await loop.run_in_executor(
            None, _send_mail, subject, body
        )

    except Exception:
        authenticator.log.exception(
            "Failed to send approval email for %s",
            name
        )
    else:
        authenticator.log.info(
            "Approval notification sent for %s",
            name
        )

    return authentication


c.Authenticator.post_auth_hook = notify_new_user


# --- Spawner: Docker ---
c.JupyterHub.spawner_class = "dockerspawner.DockerSpawner"
c.DockerSpawner.image = "vector-modelling-tutorial-user:latest"
c.DockerSpawner.network_name = f"{compose_name}_jhub" if compose_name else "jhub_jhub"
c.DockerSpawner.use_internal_ip = True
c.DockerSpawner.pull_policy = "IfNotPresent"
c.DockerSpawner.hub_connect_url = HUB_CONNECT_URL
c.Spawner.default_url = "/lab"
c.DockerSpawner.name_template = "tutorials-{username}"

# Per-user persistent home
c.DockerSpawner.volumes = {
    "tutorials-{username}": "/home/jovyan"
}

if shared_data_folder:
    c.DockerSpawner.volumes[shared_data_folder] = {
        "bind": "/srv/shared",
        "mode": "ro",
    }

if shared_tutorials_folder:
    c.DockerSpawner.volumes[shared_tutorials_folder] = {
        "bind": "/srv/tutorials",
        "mode": "ro",
    }

# Basic resource limits (optional)
c.Spawner.mem_limit = "4G"
c.Spawner.cpu_limit = 2

# Requires xfs partition with pquota enabled
# c.DockerSpawner.extra_host_config = {
#     "storage_opt": {
#         "size": "5G"
#     }
# }

# allow more time for user containers to come online
c.Spawner.http_timeout = 120      # wait up to 120s for JupyterLab to reply
c.Spawner.start_timeout = 180     # allow 3 minutes total for startup

# Clean up stopped user containers automatically
c.DockerSpawner.remove = True

# If you double-proxy, trust your inner proxy CIDR/IP (example shown)
# c.JupyterHub.trusted_downstream_ips = ["172.18.0.0/16"]

# --- Idle culler service ---
if not idle_token:
    raise SystemExit("IDLE_CULLER_TOKEN is not set; add it to your environment or .env file.")

c.JupyterHub.load_roles = [
    {
        "name": "culler",
        "description": "Allow idle-culler service to list users and cull servers",
        "scopes": ["list:users", "read:servers", "delete:servers"],
        "services": ["culler"],
    }
]

c.JupyterHub.services = [
    {
        "name": "culler",
        "command": [
            "jupyterhub-idle-culler",
            "--timeout=3600",
            "--cull-every=300",
            "--url=http://127.0.0.1:8000/tutorials/hub/api",
        ],
        "api_token": idle_token,
    }
]

c.JupyterHub.tornado_settings = {
    "headers": {
        "X-Forwarded-Proto": "https",
    }
}