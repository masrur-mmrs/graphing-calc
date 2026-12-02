#define GL_SILENCE_DEPRECATION
#include <stdlib.h>
#include <cmath>
#include <cstdio>
#include <cctype>
#include <iostream>
#include <map>
#include <memory>
#include <stdexcept>
#include <string>

#ifdef __APPLE__
#include <GLUT/glut.h>
#include <OpenGL/gl.h>
#else
#include <GL/glut.h>
#endif

using namespace std;

struct Node;
using NodePtr = shared_ptr<Node>;
using Fn = double (*)(double);

enum Kind { NUM, VAR, NEG, ADD, SUB, MUL, DIV, POW, FUNC };

struct Node {
    Kind kind;
    double val = 0.0;
    Fn fn = nullptr;
    NodePtr lhs;
    NodePtr rhs;

    explicit Node(Kind k) : kind(k) {}
};

static NodePtr makeNode(Kind k, NodePtr a = nullptr, NodePtr b = nullptr) {
    auto n = make_shared<Node>(k);
    n->lhs = a;
    n->rhs = b;
    return n;
}

static const map<string, Fn> &builtinFuncs() {
    static const map<string, Fn> funcs = {
        {"sin",   [](double v) { return sin(v); }},
        {"cos",   [](double v) { return cos(v); }},
        {"tan",   [](double v) { return tan(v); }},
        {"asin",  [](double v) { return asin(v); }},
        {"acos",  [](double v) { return acos(v); }},
        {"atan",  [](double v) { return atan(v); }},
        {"sqrt",  [](double v) { return sqrt(v); }},
        {"abs",   [](double v) { return fabs(v); }},
        {"exp",   [](double v) { return exp(v); }},
        {"ln",    [](double v) { return log(v); }},
        {"log",   [](double v) { return log10(v); }},
        {"floor", [](double v) { return floor(v); }},
        {"ceil",  [](double v) { return ceil(v); }},
    };
    return funcs;
}

class Parser {
public:
    explicit Parser(const string &raw) {
        for (char ch : raw) {
            if (!isspace((unsigned char)ch)) {
                buf += (char)tolower((unsigned char)ch);
            }
        }
    }

    NodePtr parse() {
        NodePtr root = parseExpr();
        if (pos != buf.size()) {
            fail(string("unexpected '") + buf[pos] + "'");
        }
        return root;
    }

private:
    string buf;
    size_t pos = 0;

    [[noreturn]] void fail(const string &msg) {
        throw runtime_error(msg + " (at character " + to_string(pos + 1) + ")");
    }

    bool match(char ch) {
        if (pos < buf.size() && buf[pos] == ch) {
            ++pos;
            return true;
        }
        return false;
    }

    bool peek(char ch) const {
        return pos < buf.size() && buf[pos] == ch;
    }

    NodePtr parseExpr() {
        NodePtr node = parseTerm();
        while (peek('+') || peek('-')) {
            char op = buf[pos++];
            NodePtr right = parseTerm();
            node = makeNode(op == '+' ? ADD : SUB, node, right);
        }
        return node;
    }

    bool canImplicitMul() const {
        if (pos >= buf.size()) return false;
        char ch = buf[pos];
        return isdigit((unsigned char)ch) || ch == '.' || ch == '(' || isalpha((unsigned char)ch);
    }

    NodePtr parseTerm() {
        NodePtr node = parseUnary();
        for (;;) {
            if (match('*')) {
                node = makeNode(MUL, node, parseUnary());
            } else if (match('/')) {
                node = makeNode(DIV, node, parseUnary());
            } else if (canImplicitMul()) {
                node = makeNode(MUL, node, parsePower());
            } else {
                break;
            }
        }
        return node;
    }

    NodePtr parseUnary() {
        if (match('-')) return makeNode(NEG, parseUnary());
        if (match('+')) return parseUnary();
        return parsePower();
    }

    NodePtr parsePower() {
        NodePtr base = parsePrimary();
        if (match('^')) {
            NodePtr expNode = parseUnary();
            return makeNode(POW, base, expNode);
        }
        return base;
    }

    NodePtr parsePrimary() {
        if (pos >= buf.size()) {
            fail("unexpected end of expression");
        }

        char ch = buf[pos];

        if (isdigit((unsigned char)ch) || ch == '.') {
            size_t start = pos;
            bool seenDot = false;
            while (pos < buf.size()) {
                char cur = buf[pos];
                if (isdigit((unsigned char)cur)) {
                    ++pos;
                } else if (cur == '.' && !seenDot) {
                    seenDot = true;
                    ++pos;
                } else {
                    break;
                }
            }
            string numStr = buf.substr(start, pos - start);
            if (numStr == ".") fail("invalid number");
            auto n = makeNode(NUM);
            n->val = stod(numStr);
            return n;
        }

        if (match('(')) {
            NodePtr inner = parseExpr();
            if (!match(')')) fail("missing ')'");
            return inner;
        }

        string bestName;
        for (const auto &entry : builtinFuncs()) {
            const string &name = entry.first;
            if (buf.compare(pos, name.size(), name) == 0 &&
                pos + name.size() < buf.size() &&
                buf[pos + name.size()] == '(' &&
                name.size() > bestName.size()) {
                bestName = name;
            }
        }

        if (!bestName.empty()) {
            pos += bestName.size() + 1;
            NodePtr arg = parseExpr();
            if (!match(')')) fail("missing ')' after function argument");
            auto n = makeNode(FUNC, arg);
            n->fn = builtinFuncs().at(bestName);
            return n;
        }

        if (buf.compare(pos, 2, "pi") == 0) {
            pos += 2;
            auto n = makeNode(NUM);
            n->val = 3.14159265358979323846;
            return n;
        }

        if (match('x')) {
            return makeNode(VAR);
        }

        if (match('e')) {
            auto n = makeNode(NUM);
            n->val = exp(1.0);
            return n;
        }

        fail(string("unknown symbol '") + ch + "'");
    }
};

static double evalNode(const Node *n, double x) {
    switch (n->kind) {
    case NUM:  return n->val;
    case VAR:  return x;
    case NEG:  return -evalNode(n->lhs.get(), x);
    case ADD:  return evalNode(n->lhs.get(), x) + evalNode(n->rhs.get(), x);
    case SUB:  return evalNode(n->lhs.get(), x) - evalNode(n->rhs.get(), x);
    case MUL:  return evalNode(n->lhs.get(), x) * evalNode(n->rhs.get(), x);
    case DIV:  return evalNode(n->lhs.get(), x) / evalNode(n->rhs.get(), x);
    case POW:  return pow(evalNode(n->lhs.get(), x), evalNode(n->rhs.get(), x));
    case FUNC: return n->fn(evalNode(n->lhs.get(), x));
    }
    return 0.0;
}

static NodePtr gExpr;
static string gEqLabel;
static int gWinW = 800;
static int gWinH = 800;
static double gCenterX = 0.0;
static double gCenterY = 0.0;
static double gHalfHeight = 10.0;
static double gDefaultHalfHeight = 10.0;

static void drawString(double x, double y, const string &str) {
    glRasterPos2d(x, y);
    for (char c : str) {
        glutBitmapCharacter(GLUT_BITMAP_HELVETICA_12, c);
    }
}

static double pickGridStep(double span) {
    double rough = span / 10.0;
    double mag = pow(10.0, floor(log10(rough)));
    double norm = rough / mag;
    double mult = norm < 1.5 ? 1.0 : norm < 3.5 ? 2.0 : norm < 7.5 ? 5.0 : 10.0;
    return mult * mag;
}

static double clampVal(double v, double lo, double hi) {
    if (v < lo) return lo;
    if (v > hi) return hi;
    return v;
}

static void renderScene() {
    double halfH = gHalfHeight;
    double halfW = gHalfHeight * (double)gWinW / (double)gWinH;
    double xmin = gCenterX - halfW;
    double xmax = gCenterX + halfW;
    double ymin = gCenterY - halfH;
    double ymax = gCenterY + halfH;
    double pxW = (xmax - xmin) / gWinW;
    double pxH = (ymax - ymin) / gWinH;

    glMatrixMode(GL_PROJECTION);
    glLoadIdentity();
    gluOrtho2D(xmin, xmax, ymin, ymax);
    glMatrixMode(GL_MODELVIEW);
    glLoadIdentity();

    glClear(GL_COLOR_BUFFER_BIT);

    double stepX = pickGridStep(xmax - xmin);
    double stepY = pickGridStep(ymax - ymin);
    double step = stepX < stepY ? stepX : stepY;
    long gxMin = (long)ceil(xmin / step);
    long gxMax = (long)floor(xmax / step);
    long gyMin = (long)ceil(ymin / step);
    long gyMax = (long)floor(ymax / step);

    glLineWidth(1.0f);
    glColor3f(0.88f, 0.88f, 0.88f);
    glBegin(GL_LINES);
    for (long k = gxMin; k <= gxMax; ++k) {
        glVertex2d(k * step, ymin);
        glVertex2d(k * step, ymax);
    }
    for (long k = gyMin; k <= gyMax; ++k) {
        glVertex2d(xmin, k * step);
        glVertex2d(xmax, k * step);
    }
    glEnd();

    glLineWidth(2.0f);
    glColor3f(0.35f, 0.35f, 0.35f);
    glBegin(GL_LINES);
    glVertex2d(xmin, 0.0);
    glVertex2d(xmax, 0.0);
    glVertex2d(0.0, ymin);
    glVertex2d(0.0, ymax);
    glEnd();

    char labelBuf[64];
    double labelY = clampVal(0.0, ymin + 20.0 * pxH, ymax - 4.0 * pxH);
    double labelX = clampVal(0.0, xmin + 4.0 * pxW, xmax - 50.0 * pxW);
    glColor3f(0.2f, 0.2f, 0.2f);
    for (long k = gxMin; k <= gxMax; ++k) {
        if (k == 0) continue;
        snprintf(labelBuf, sizeof(labelBuf), "%g", k * step);
        drawString(k * step + 3.0 * pxW, labelY - 14.0 * pxH, labelBuf);
    }
    for (long k = gyMin; k <= gyMax; ++k) {
        if (k == 0) continue;
        snprintf(labelBuf, sizeof(labelBuf), "%g", k * step);
        drawString(labelX + 5.0 * pxW, k * step + 3.0 * pxH, labelBuf);
    }
    drawString(labelX + 5.0 * pxW, labelY - 14.0 * pxH, "0");

    glEnable(GL_BLEND);
    glBlendFunc(GL_SRC_ALPHA, GL_ONE_MINUS_SRC_ALPHA);
    glEnable(GL_LINE_SMOOTH);
    glLineWidth(2.5f);
    glColor3f(0.85f, 0.1f, 0.15f);

    int samples = gWinW * 2;
    bool stripOpen = false;
    double prevY = 0.0;
    for (int i = 0; i <= samples; ++i) {
        double x = xmin + (xmax - xmin) * i / samples;
        double y = evalNode(gExpr.get(), x);

        if (!isfinite(y) || fabs(y) > 1e7) {
            if (stripOpen) {
                glEnd();
                stripOpen = false;
            }
            continue;
        }
        if (stripOpen && prevY * y < 0.0 && fabs(y - prevY) > (ymax - ymin)) {
            glEnd();
            stripOpen = false;
        }
        if (!stripOpen) {
            glBegin(GL_LINE_STRIP);
            stripOpen = true;
        }
        glVertex2d(x, y);
        prevY = y;
    }
    if (stripOpen) {
        glEnd();
    }
    glDisable(GL_LINE_SMOOTH);
    glDisable(GL_BLEND);

    glColor3f(0.0f, 0.0f, 0.0f);
    drawString(xmin + 10.0 * pxW, ymax - 20.0 * pxH, gEqLabel);

    glutSwapBuffers();
}

static void handleReshape(int w, int h) {
    if (h <= 0) h = 1;
    gWinW = w;
    gWinH = h;
    glViewport(0, 0, w, h);
}

static void handleKey(unsigned char key, int, int) {
    switch (key) {
    case '+':
    case '=':
        gHalfHeight *= 0.8;
        break;
    case '-':
    case '_':
        gHalfHeight *= 1.25;
        break;
    case 'r':
    case 'R':
        gCenterX = 0.0;
        gCenterY = 0.0;
        gHalfHeight = gDefaultHalfHeight;
        break;
    case 'q':
    case 'Q':
    case 27:
        exit(EXIT_SUCCESS);
    default:
        return;
    }
    glutPostRedisplay();
}

static void handleSpecialKey(int key, int, int) {
    double panStep = gHalfHeight * 0.1;
    switch (key) {
    case GLUT_KEY_LEFT:
        gCenterX -= panStep;
        break;
    case GLUT_KEY_RIGHT:
        gCenterX += panStep;
        break;
    case GLUT_KEY_UP:
        gCenterY += panStep;
        break;
    case GLUT_KEY_DOWN:
        gCenterY -= panStep;
        break;
    default:
        return;
    }
    glutPostRedisplay();
}

static void printUsage(const char *progName) {
    cerr << "Usage: " << progName << " --equation \"y = <expression in x>\" [--range N]\n\n"
         << "Examples:\n"
         << "  " << progName << " --equation \"y = x + 3\"\n"
         << "  " << progName << " --equation \"y = x^2 + 2*x + 5\"\n"
         << "  " << progName << " --equation \"y = sin(x) * x\" --range 15\n\n"
         << "Options:\n"
         << "  --equation, -e   equation to plot (quote it so the shell doesn't mangle '*')\n"
         << "  --range N        half-height of the visible area in world units (default 10)\n\n"
         << "Syntax: + - * / ^ ( ), implicit multiplication (2x), constants pi and e,\n"
         << "        functions sin cos tan asin acos atan sqrt abs exp ln log floor ceil\n\n"
         << "Keys:   + / -  zoom    arrows  pan    r  reset    q / Esc  quit\n";
}

static bool hasPrefix(const string &str, const string &prefix) {
    return str.compare(0, prefix.size(), prefix) == 0;
}

int main(int argc, char *argv[]) {
    string rawEq;
    bool gotEq = false;

    for (int i = 1; i < argc; ++i) {
        string arg = argv[i];
        if (arg == "--equation" || arg == "-e") {
            gotEq = true;
            while (i + 1 < argc && !hasPrefix(argv[i + 1], "--")) {
                if (!rawEq.empty()) rawEq += ' ';
                rawEq += argv[++i];
            }
        } else if (hasPrefix(arg, "--equation=")) {
            gotEq = true;
            rawEq = arg.substr(11);
        } else if (arg == "--range" && i + 1 < argc) {
            gDefaultHalfHeight = gHalfHeight = atof(argv[++i]);
            if (gHalfHeight <= 0.0) {
                cerr << "Error: --range must be positive\n";
                return EXIT_FAILURE;
            }
        } else if (arg == "--help" || arg == "-h") {
            printUsage(argv[0]);
            return EXIT_SUCCESS;
        } else {
            cerr << "Unknown argument: " << arg << "\n\n";
            printUsage(argv[0]);
            return EXIT_FAILURE;
        }
    }

    if (!gotEq || rawEq.empty()) {
        cerr << "Error: no equation given.\n\n";
        printUsage(argv[0]);
        return EXIT_FAILURE;
    }

    string rhs = rawEq;
    size_t eqPos = rawEq.find('=');
    if (eqPos != string::npos) {
        string lhs;
        for (char c : rawEq.substr(0, eqPos)) {
            if (!isspace((unsigned char)c)) {
                lhs += (char)tolower((unsigned char)c);
            }
        }
        rhs = rawEq.substr(eqPos + 1);
        if (lhs != "y" || rhs.find('=') != string::npos) {
            cerr << "Error: equation must have the form  y = f(x)\n";
            return EXIT_FAILURE;
        }
    }

    try {
        gExpr = Parser(rhs).parse();
    } catch (const exception &ex) {
        cerr << "Error parsing equation: " << ex.what() << "\n";
        return EXIT_FAILURE;
    }

    size_t firstNonSpace = rhs.find_first_not_of(' ');
    gEqLabel = "y = " + (firstNonSpace == string::npos ? string() : rhs.substr(firstNonSpace));

    glutInit(&argc, argv);
    glutInitWindowSize(gWinW, gWinH);
    glutInitWindowPosition(10, 10);
    glutInitDisplayMode(GLUT_RGB | GLUT_DOUBLE);
    glutCreateWindow(("2D Graphing Calculator  -  " + gEqLabel).c_str());
    glClearColor(1.0f, 1.0f, 1.0f, 1.0f);

    glutDisplayFunc(renderScene);
    glutReshapeFunc(handleReshape);
    glutKeyboardFunc(handleKey);
    glutSpecialFunc(handleSpecialKey);

    glutMainLoop();
    return EXIT_SUCCESS;
}